(in-ns 'typespec.check)

(defn- array-sequence-element [member]
  (let [element (array-read-type member)]
    (if (and (:platform member) (t/nilable? {} element))
      (assoc (t/remove-nil {} element) :platform true)
      element)))

(def ^:private primitive-boxes
  {'boolean Boolean 'byte Byte 'char Character 'short Short
   'int Integer 'long Long 'float Float 'double Double})

(defn- jvm-value-type [class-name]
  (let [type (t/class-type class-name)]
    (if (#{:int :double} (:name type))
      (assoc type :java-boxed-class (or (some-> ^Class (primitive-boxes (symbol class-name)) .getName) class-name))
      type)))

(defn- known-number-box ^Class [type]
  (or (t/literal-number-class type)
      (some-> (:java-boxed-class type) t/load-class)
      (when (and (= :class (:t type)) (#{:int :double} (t/class->prim (:name type))))
        (or (primitive-boxes (symbol (:name type))) (t/load-class (:name type))))))

(defn- annotated-java-type [class-name nullness nil-explanation]
  (let [base (if (= "java.lang.Object" class-name)
               {:t :class :name class-name}
               (jvm-value-type class-name))]
    (case nullness
      :nullable (with-meta (t/union base t/nil-t) {:null-return nil-explanation})
      :non-null (vary-meta base assoc ::java-non-null true))))

(defn- with-java-list-items [type items]
  (let [size (count items)]
    (length/with-bounds (assoc type :java-list-items items :java-list-elements (apply t/union items)) size size)))

(defn- ordered-list-items [member]
  (or (:java-list-items member)
      (when (#{:vector :seq :sequential} (:kind member)) (:items member))))

(defn- immutable-empty-java-collection [declaring name class-name]
  (when (and (= "java.util.Collections" declaring)
             (#{"EMPTY_LIST" "EMPTY_MAP" "EMPTY_SET" "emptyList" "emptyMap" "emptySet"
                "emptySortedMap" "emptySortedSet" "emptyNavigableMap" "emptyNavigableSet"} name))
    (cond-> (length/with-bounds (assoc (annotated-java-type class-name :non-null nil) :java-empty-collection? true) 0 0)
      (= "java.util.List" class-name) (with-java-list-items []))))

(defn- with-java-lower-bounds [facts bounds]
  (reduce-kv (fn [facts i {:keys [argument nullness]}]
               (cond-> (update-in facts [:java-write-argument-types i] (fnil conj #{}) argument)
                 (= :non-null nullness) (update :java-write-non-null-args (fnil conj #{}) i)))
             facts bounds))

(defn- captured-collection-facts [{:keys [class args nullness variance]}]
  (let [arity (t/java-generic-parameter-count class)]
    (when arity
      (let [arguments (mapv #(when (#{nil :extends} %2) %1) args variance)
            nullness (mapv #(when %1 %2) arguments nullness)
            upper-slots (into #{} (keep-indexed #(when (#{:extends :unbounded} %2) %1)) variance)
            facts (t/java-parameter-facts arguments nullness)]
        (cond-> facts
          (and (= 1 arity) (contains? upper-slots 0))
          (assoc :java-element-upper-bound (or (t/java-argument-class (first arguments)) "java.lang.Object"))

          (and (= 2 arity) (seq upper-slots))
          (assoc :java-map-covariant-slots upper-slots))))))

(defn- java-element-class [member]
  (let [bound (:java-element-upper-bound member)]
    (or (when (not= "java.lang.Object" bound) bound)
        (:java-element-class member))))

(defn- java-element-info [member owner]
  (if-let [class-name (java-element-class member)]
    (let [entry-fields (:java-element-entry-fields member)]
      (if-let [argument (nested-java-argument member 0)]
        [class-name (:java-element-nullness member) entry-fields argument]
        (cond-> [class-name (:java-element-nullness member)]
          entry-fields (conj entry-fields))))
    (java-super-argument-info member owner 0)))

(defn- with-java-class-facts [type facts]
  (case (:t type)
    :class (merge type facts)
    :union (update type :types #(mapv (fn [member] (with-java-class-facts member facts)) %))
    type))

(defn- java-generic-receiver [class-name args nullness]
  {:owner class-name :args args :nullness nullness})

(defn- nested-java-argument-facts [{:keys [class args nullness]}]
  (if (t/java-generic-parameter-count class)
    (assoc (t/java-parameter-facts args nullness) :java-known-args args)
    {:java-generic-receiver (java-generic-receiver class args nullness)}))

(defn- java-element-type [[class-name nullness entry-fields argument] shown]
  (cond-> (cond
            nullness (annotated-java-type class-name nullness "the Java collection can contain null")
            class-name (t/platform (jvm-value-type class-name) shown)
            :else t/unknown)
    entry-fields (with-java-class-facts {:java-entry-fields entry-fields})
    argument (with-java-class-facts (nested-java-argument-facts argument))))

(defn- character-sequence-class? [member]
  (when-let [^Class cls (final-value-class member)]
    (and (.isAssignableFrom CharSequence cls)
         (not-any? #(.isAssignableFrom ^Class % cls)
                   [clojure.lang.Indexed clojure.lang.Seqable java.lang.Iterable]))))

(defn- member-element [member]
  (case (:t member)
    :coll (or (:seqable-element member) (:of member))
    (:nil :never) t/never
    :map-of (t/prim :vector)
    :map (if (:map-index member) (t/prim :vector) t/unknown)
    :class (cond
             (:seqable-element member) (:seqable-element member)
             (and (:java-element-value member) (t/sub? {} member (t/class-type "java.lang.Iterable")))
             (:java-element-value member)
             (:java-list-elements member) (:java-list-elements member)
             (str/starts-with? (:name member) "[") (array-sequence-element member)
             (character-sequence-class? member) (t/class-type "java.lang.Character")
             :else
             (if-let [[class-name :as info]
                      (if (java-element-class member)
                        (when (t/sub? {} member (t/class-type "java.lang.Iterable"))
                          (java-element-info member "java.lang.Iterable"))
                        (java-super-argument-info member "java.lang.Iterable" 0))]
               (java-element-type info (java/short-name class-name))
               t/unknown))
    (:prim :lit) (if (or (= :string (:name member)) (string? (:val member)))
                   (t/class-type "java.lang.Character") t/unknown)
    :unknown (located-unknown-result member)
    t/unknown))

(defn- elem-type [ctx ty]
  (t/with-assumption (apply t/union (map member-element (t/read-members (:env ctx) ty)))
                     (t/assumption ty)))

(defn- literal-string-size [member]
  (when (and (= :lit (:t member)) (string? (:val member)))
    (count (:val member))))

(defn- string-character-at [^String value index]
  (t/character-literal (.charAt value (int index))))

(defn- sequence-member-bounds [member]
  (if-some [size (or (:array-length member)
                     (if (= :nil (:t member)) 0 (literal-string-size member)))]
    [size size]
    (length/bounds member)))

(defn- ordered-reduction-items [type]
  (when (and (= :coll (:t type)) (#{:vector :seq :sequential} (:kind type)) (not (:platform type)))
    (:items type)))

(defn- string-member-bounds [member]
  (cond
    (= :nil (:t member)) [0 0]
    (or (= :string (:name member)) (string? (:val member))) (sequence-member-bounds member)
    (#{:char "char" "java.lang.Character"} (:name member)) [1 1]))

(defn- string-argument-bounds [ctx type]
  (let [parts (for [member (t/members (:env ctx) (eff ctx type))
                    :let [[lower upper] (string-member-bounds member)]]
                [(if (:platform member) 0 lower) upper])]
    (when (and (seq parts) (every? second parts))
      [(apply min (map first parts)) (apply max (map second parts))])))

(defn- stringified-bounds [ctx type]
  (let [parts (for [member (t/members (:env ctx) (eff ctx type))
                    :let [value (:val member)
                          [lo hi] (or (string-member-bounds member)
                                      (when (::t/nonempty-name? member) [1 nil])
                                      (when (and (= :lit (:t member))
                                                 (or (keyword? value) (symbol? value)
                                                     (boolean? value) (integer? value)))
                                        (let [size (count (str value))] [size size]))
                                      (when-let [[lower upper] (fixed-integer-bounds ctx member true)]
                                        [(count (str (cond (pos? lower) lower (neg? upper) upper :else 0)))
                                         (max (count (str lower)) (count (str upper)))])
                                      [0 nil])]]
                [(if (:platform member) 0 lo) hi])]
    (if (seq parts)
      [(apply min (map first parts))
       (when (every? second parts) (apply max (map second parts)))]
      [0 nil])))

(defn- sequence-summary
  ([ctx source] (sequence-summary ctx source elem-type))
  ([ctx source element-type]
   (let [parts (for [member (t/members (:env ctx) source)
                     :let [element (element-type ctx member)
                           [lo hi] (if (= t/never element) [0 0] (sequence-member-bounds member))]]
                 {:lower lo :upper hi
                  :element (if (= 0 hi) t/never element)})]
     {:lower (apply min (map :lower parts))
      :upper (when (every? :upper parts) (apply max (map :upper parts)))
      :element (t/with-assumption (apply t/union (map :element parts)) (t/assumption source))})))

(defn- positional-bounds? [member]
  (or (:items member) (length/constrained? member) (::split-fields (meta member)) (= :nil (:t member))
      (some? (:array-length member)) (some? (literal-string-size member))))

(defn- indexed
  "Element access is not checked for emptiness (as in TypeScript by default); :strict-nil makes it T | nil."
  [el]
  (if (#{:unknown :any :never :nil} (:t el)) el (assoc el :platform true)))

(defn- iterate-seed [member]
  (when (= "clojure.lang.Iterate" (:jvm-class member)) (:iterate-seed member)))

(def ^:private sequence-prefix-limit 16)

(defn- string-prefix [member start size reverse?]
  (when (and (literal-string-size member) (pos? size))
    (let [last-index (dec (+ start size))]
      (mapv #(string-character-at (:val member) (if reverse? (- last-index %) (+ start %)))
            (range (min size sequence-prefix-limit))))))

(defn- append-sequence-prefix [prefix items]
  (if items (into prefix (take (- sequence-prefix-limit (count prefix))) items) prefix))

(defn- sequence-prefix-items [member]
  (when-let [items (:prefix-items member)]
    (when (and (#{:seq :vector} (:kind member)) (<= (count items) (get member :min-count 0)))
      items)))

(defn- sequence-prefix-item [member index]
  (or (get (sequence-prefix-items member) index)
      (when-let [size (literal-string-size member)]
        (when (and (<= 0 index) (< index size))
          (string-character-at (:val member) index)))
      (when (zero? index) (iterate-seed member))))

(defn- position-nil-reason [ctx members i]
  ;; Classify only when a missing slot and a stored nil are distinguishable.
  (when (and (nat-int? i) (seq members) (every? #(#{:coll :nil} (:t %)) members))
    (let [missing? (some #(<= (first (sequence-member-bounds %)) i) members)
          env (assoc (:env ctx) :strict-nil true)
          elements (keep (fn [m]
                           (let [[_ hi] (sequence-member-bounds m)]
                             (when (or (nil? hi) (< i hi))
                               (or (get (:items m) i) (sequence-prefix-item m i) (member-element m)))))
                         members)]
      (cond
        (and missing? (every? #(= :proved (:status (t/sub-result env % t/some-t))) elements)) :short-sequence
        (and (not missing?) (some #(t/nilable? (:env ctx) %) elements)) :nil-element))))

(defn- sequence-nil-reason [ctx ^LocatedBinding binding]
  (let [step (peek (.-path binding))]
    (position-nil-reason ctx (.-sequence-members binding) (if (map? step) (:seq-index step) step))))

(defn- positional-type
  ([ctx ty i] (positional-type ctx ty i (t/read-members (:env ctx) ty)))
  ([ctx ty i members]
   (t/with-assumption
    (if (some positional-bounds? members)
      (apply t/union (for [m members
                           :let [prefix-item (sequence-prefix-item m i)]]
                       (cond
                         (:items m) (get (:items m) i t/nil-t)
                         prefix-item prefix-item
                         (= :nil (:t m)) t/nil-t
                         (positional-bounds? m)
                         (let [[lo hi] (sequence-member-bounds m)]
                           (cond
                             (or (neg? i) (and hi (>= i hi))) t/nil-t
                             (< i lo) (member-element m)
                             :else (t/union (member-element m) t/nil-t)))
                         :else (eff ctx (indexed (member-element m))))))
      (indexed (apply t/union (map member-element members))))
    (t/assumption ty))))

(defn- sequence-position-type [ctx ty i]
  (let [members (map (fn [member]
                       (if-some [items (:java-list-items member)]
                         (t/tuple items)
                         (or (map-entry-sequence member) member)))
                     (t/read-members (:env ctx) ty))
        result (positional-type ctx ty i members)]
    (if-let [reason (when (and (not (::t/nil-reason (meta result))) (t/nilable? (:env ctx) result))
                      (position-nil-reason ctx members i))]
      (vary-meta result assoc ::t/nil-reason reason)
      result)))

(defn- entry-positions [member]
  (if (or (:java-entry-fields member) (:java-entry-items member))
    (t/tuple (mapv #(java-entry-field-type member %) [0 1]))
    member))

(declare ^:private literal-list?)

(defn- tail-class [member lo hi nullable? rest?]
  (let [source (:jvm-class member)
        result (case source
                 ("clojure.lang.PersistentArrayMap$Seq" "clojure.lang.ArraySeq") source
                 "clojure.lang.PersistentVector" "clojure.lang.PersistentVector$ChunkedSeq"
                 "clojure.lang.APersistentVector$SubVector" "clojure.lang.APersistentVector$Seq"
                 ("clojure.lang.PersistentHashSet" "clojure.lang.PersistentTreeSet") "clojure.lang.APersistentMap$KeySeq"
                 "clojure.lang.PersistentTreeMap" "clojure.lang.PersistentTreeMap$Seq"
                 ("clojure.lang.LongRange" "clojure.lang.Range" "clojure.lang.StringSeq"
                  "clojure.lang.PersistentVector$ChunkedSeq"
                  "clojure.lang.Repeat" "clojure.lang.Iterate" "clojure.lang.Cycle") source
                 "clojure.lang.LazySeq" (:seq-class member)
                 (cond
                   (literal-string-size member) "clojure.lang.StringSeq"
                   (= :array (:map-storage member)) "clojure.lang.PersistentArrayMap$Seq"
                   (and (= :hash (:map-storage member)) (= 0 hi))
                   "clojure.lang.PersistentList$EmptyList"
                   (and source (str/starts-with? source "clojure.lang.ArraySeq$")) source
                   :else (when-let [component (array-component member)]
                           (if (.isPrimitive ^Class component)
                             (str "clojure.lang.ArraySeq$ArraySeq_" (.getName ^Class component))
                             "clojure.lang.ArraySeq"))))]
    (when result
      (cond (and rest? (= source "clojure.lang.LazySeq"))
            (let [[lower upper] (length/bounds member)]
              (cond (= 0 upper) "clojure.lang.PersistentList$EmptyList"
                    (zero? lower) nil
                    (or (= result "clojure.lang.Cons") (= upper 1)) "clojure.lang.LazySeq"
                    (> lower 1) result))
            (= 0 hi) (when-not nullable? "clojure.lang.PersistentList$EmptyList")
            (or nullable? (pos? lo)) result))))

(defn- sequence-tail [ctx ty skip nullable? & [rest?]]
  (t/with-assumption
   (apply t/union
          (for [member (t/members (:env ctx) (eff ctx ty))]
            (if (= :never (:t member))
              t/never
              (let [items (or (:items member) (:java-list-items member))
                    prefix (sequence-prefix-items member)
                    map-source? (= :map (:t member))
                    entry-map (if (or map-source? (= :map-of (:t member)))
                                (cond-> (dissoc member :fresh) (:fresh member) (assoc :plain-map? true))
                                (:entry-map member))
                    [min-count max-count] (if map-source?
                                            (let [required (count (:req member))]
                                              [required (when (:complete-keys? member)
                                                          (+ required (count (:opt member))))])
                                            (sequence-member-bounds member))
                    lo (max 0 (- min-count skip))
                    hi (when max-count (max 0 (- max-count skip)))
                    string-items (string-prefix member skip hi false)
                    tail (cond
                           (and nullable? (= 0 hi)) t/nil-t
                           items (let [selected (subvec items (min skip (count items)))
                                       type (assoc (t/tuple selected) :kind :seq)]
                                   (cond-> type
                                     (literal-list? member)
                                     (assoc :jvm-class (if (seq selected)
                                                         "clojure.lang.PersistentList"
                                                         "clojure.lang.PersistentList$EmptyList"))
                                     (and (seq selected) (= :coll (:t member)) (:seqable-element member))
                                     (assoc :of (:of member) :seqable-element (:seqable-element member))))
                           :else (cond-> (length/with-bounds {:t :coll :kind :seq
                                                            :of (if (= 0 hi)
                                                                  t/never
                                                                  (or (:of (map-entry-sequence member))
                                                                      (if (= :coll (:t member))
                                                                        (:of member)
                                                                        (member-element member))))}
                                                           (if nullable? (max lo 1) lo) hi)
                                   (and entry-map (zero? skip)) (assoc :entry-map entry-map)
                                   string-items (assoc :prefix-items string-items :jvm-class "clojure.lang.StringSeq")
                                   (and (= :coll (:t member)) (not= 0 hi) (:seqable-element member))
                                   (assoc :seqable-element (:seqable-element member))
                                   (and prefix (< skip (count prefix))) (assoc :prefix-items (subvec prefix (int skip)))))]
                (let [class-name (tail-class member lo hi nullable? rest?)
                      ;; A hash map may yield a NodeSeq, an ArrayNode seq or
                      ;; a Cons for a nil key. None implements Counted.
                      tail (cond-> tail
                             class-name (assoc :jvm-class class-name)
                             (and (= :hash (:map-storage member)) (not= 0 hi)
                                  (or nullable? (pos? lo))) (assoc :map-storage :hash))]
                  (if (and nullable? (zero? lo)) (t/union tail t/nil-t) tail))))))
   (t/assumption ty)))

(defn- positional-rest [ctx ty i]
  (sequence-tail ctx ty i true))

(defn- java-hint-overlap? [left right]
  (when (and (= :class (:t left) (:t right))
             (not (::t/exact-jvm-class (meta left))))
    ;; A subclass can implement an interface absent from its declared base.
    ;; The hint is still an assumption, not proof of that implementation.
    (let [^Class a (t/load-class (:name left))
          ^Class b (t/load-class (:name right))]
      (and a b
           (or (and (.isInterface a) (.isInterface b))
               (and (or (.isInterface a) (.isInterface b))
                    (not (Modifier/isFinal (.getModifiers a)))
                    (not (Modifier/isFinal (.getModifiers b)))
                    (not (.isSealed a)) (not (.isSealed b))))))))

(defn- hint-conflicts? [env actual hint]
  (let [hint (dissoc hint :platform)]
    (not-any? (fn [member]
                (or (t/sub? env member hint)
                    (and (not (::t/exact-jvm-class (meta member))) (t/sub? env hint member))
                    (java-hint-overlap? member hint)))
              (t/members env actual))))

(defn- check-resolved-hint! [ctx tag h actual what role]
  (let [env (:env ctx)
        a (t/remove-nil env (eff ctx actual))
        declared? (and (::declared-hint? ctx) (#{:binding :return} role))
        status (cond
                 (= :never (:t a)) (if declared? :declared :proved)
                 (#{:unknown :any} (:t a)) (cond declared? :declared (= :any (:t h)) :proved :else :assumed)
                 (t/sub? env a h) (if declared? :declared :proved)
                 (hint-conflicts? env a h) :conflict
                 :else :assumed)]
    (coverage/hint! ctx tag status role actual h)
    (case status
      :conflict
      (let [details (when-let [sites (seq (::expected-origins ctx))] {:related (vec sites)})]
        (apply report! ctx tag "TSP2322"
               (str "hint " (t/show h) " contradicts the " what ": " (t/show (dissoc actual :platform)))
               (mapcat identity details)))
      :assumed
      (when (#{:warning :error} (get-in ctx [:opts :levels 'TSP111-02]))
        (report! ctx tag "TSP111-02" (str "the hint " (t/show h) " is not proved by " (t/show actual))
                 :severity :warning :reasons #{:type-hint}))
      nil)))

(defn- check-tag-resolution! [ctx node role]
  (when-let [raw (env/raw-tag-node node)]
    (when (and (not= :nil (:op raw)) (not (env/hint-type (:file ctx) node)))
      (coverage/hint! ctx raw :unresolved role nil nil)
      (coverage/uncovered! ctx raw :unresolved-type-hint)
      (when (#{:warning :error} (get-in ctx [:opts :levels 'TSP111-01]))
        (report! ctx raw "TSP111-01" (str "cannot resolve type hint " (parse/unparse raw))
                 :severity :warning :reasons #{:unresolved-type-hint})))))

(defn- check-hint!
  "A hint that cannot be true for the value it is put on."
  [ctx node actual what role]
  (if-let [h (env/hint-type (:file ctx) node)]
    (do (check-resolved-hint! ctx (env/tag-node node) h actual what role)
        h)
    (check-tag-resolution! ctx node role)))

(defn- check-primitive-arity! [ctx params fixed rest]
  (let [tags (filter env/primitive-tag? (keep env/tag-node (conj fixed rest params)))]
    (doseq [tag tags :when (not (#{"long" "double"} (str (:val tag))))]
      (report! ctx tag "TSP111-03" "Clojure fn supports only long and double primitive hints"))
    (when (seq tags)
      (cond
        rest (report! ctx params "TSP111-03" "functions taking or returning primitives cannot be variadic")
        (> (count fixed) 4) (report! ctx params "TSP7025" "functions taking primitives support only 4 or fewer parameters")))))

(defn- anonymous-java-parents? [env member]
  (and (= :class (:t member))
       (< 1 (count (:interfaces member)))
       (not (contains? (:source-class-names env) (:name member)))))

(defn- known-value-shape? [member]
  (case (:t member)
    (:coll :map :map-of) true
    :prim (and (= :string (:name member)) (length/constrained? member))
    :lit true
    false))

(defn- compatible-array-hint? [env present hint]
  (and (array-component hint) (seq present)
       (every? #(and (array-component %) (t/sub? env % hint)) present)))

(defn- array-hint-facts [hint present]
  (let [bounds (map sequence-member-bounds present)
        lower (apply min (map first bounds))
        upper (when (every? second bounds) (apply max (map second bounds)))
        exact-class? (every? #(and (= (:name %) (:name hint)) (:exact-array? %)) present)]
    (cond-> hint
      (= lower upper) (assoc :array-length lower)
      (not= lower upper) (length/with-bounds lower upper)
      exact-class? (assoc :exact-array? true))))

(defn- hinted-value-type [env original hint]
  (let [members (t/members env original)
        present (remove #(= :nil (:t %)) members)
        array-hint? (compatible-array-hint? env present hint)
        [facts & others] (distinct (map #(select-keys % (cond-> [:java-element-class :java-element-nullness
                                                                :java-element-upper-bound :java-element-value :java-x509-factory? :java-list-elements
                                                                :java-class-target :java-class-array?
                                                                :java-empty-collection? :java-list-items :java-random-access-list? :java-factory-list?
                                                                :regex-groups :regex-required-groups :regex-total? :regex-decimals
                                                                :java-map-classes :java-map-nullness :java-known-args :java-generic-receiver :java-map-content
                                                                :java-argument-bounds
                                                                :java-map-covariant-slots :java-write-non-null-args :java-write-argument-types
                                                                :java-entry-fields :java-entry-items :java-element-entry-fields :future-result :java-optional
                                                                :java-exception]
                                                         (or (:java-random-access-list? %) (:java-map-content %) (:java-element-value %))
                                                         (conj :min-count :max-count)))
                                        present))
        hint (cond-> hint
               (and (= :class (:t hint)) (seq facts) (empty? others)
                    (every? #(t/sub? env % hint) present))
               (merge (cond-> facts
                        (:java-empty-collection? facts) (length/with-bounds 0 0)
                        (:java-list-items facts) (length/with-bounds (count (:java-list-items facts)) (count (:java-list-items facts)))))
               array-hint? (array-hint-facts present))
        nil-member (or (first (filter #(= :nil (:t %)) members))
                       ;; An opaque Java return type can absorb nil in a union.
                       (when (:null-return (meta original)) t/nil-t))]
    (cond-> (cond
              (= :never (:t original)) original
              (and (some #(or (= :brand (:t %)) (t/cell-classes (:t %)) (anonymous-java-parents? env %)) present)
                   (every? #(t/sub? env % hint) present)) original
              (and nil-member (= :any (:t hint))) original
              (and (nil? nil-member) (not (:platform original))
                   (or (:non-nil? original) (::java-non-null (meta original))
                       (and (:strict-nil env) (seq present)
                            (every? #(case (:t %)
                                       (:lit :prim :class :coll :map :map-of :fn :atom :volatile :some) true
                                       false)
                                    present))))
              (with-meta (dissoc hint :platform)
                (cond-> (meta original) (not= (:name original) (:name hint)) (dissoc ::t/exact-jvm-class)))
              (nil? nil-member) hint
              (every? #(= :nil (:t %)) members) nil-member
              :else (with-meta (t/union (dissoc hint :platform) nil-member)
                      (select-keys (meta original) [:null-return ::t/assumption])))
      (and array-hint? (nil? nil-member) (not (:platform original)) (not-any? :platform present))
      (dissoc :platform)
      array-hint? (t/with-assumption (t/assumption original)))))

(defn- hinted-expression-type [env original hint]
  (let [members (t/members (assoc env :strict-nil true) original)
        present (remove #(= :nil (:t %)) members)
        hinted (hinted-value-type env original hint)]
    (if (and (not= :any (:t hint)) (or (compatible-array-hint? env present hint) (some known-value-shape? present))
             (every? #(t/sub? env % hint) present))
      ;; Java overload selection still uses the explicit class at the tagged expression.
      (vary-meta original assoc ::java-expression-type
                 (cond-> hinted
                   (not-any? t/may-be-nil-leaf? members) (dissoc :platform)))
      hinted)))

(defn- java-expression-type [node ty]
  (let [hinted (::java-expression-type (meta ty))]
    (if (and hinted (env/tag-node node)) hinted ty)))

(defn- invalid-position-input? [seq-input? member]
  (case (:t member)
    (:map :map-of) (not seq-input?)
    :coll (and (= :set (:kind member)) (not seq-input?))
    :lit (not (string? (:val member)))
    :prim (or (#{:int :double :boolean :keyword :symbol :uuid} (:name member))
              (and (not seq-input?) (#{:map :set} (:name member))))
    :class (when-let [^Class cls (or (final-value-class member)
                                     (when (::t/exact-jvm-class (meta member))
                                       (t/load-class (:name member))))]
             (if seq-input?
               (not (guards/seqable-class? cls))
               (not (or (.isArray cls)
                        (and (.isAssignableFrom java.util.RandomAccess cls)
                             (.isAssignableFrom java.util.List cls))
                        (some #(.isAssignableFrom ^Class % cls)
                              [clojure.lang.Indexed CharSequence java.util.regex.Matcher
                               java.util.Map$Entry clojure.lang.Sequential])))))
    false))

(defn- vector-pattern-operation [pattern]
  (let [positional (take-while #(not (and (= :kw (:op %)) (= :as (:val %)))) (:children pattern))]
    (when (seq positional)
      (if (some #(and (= :sym (:op %)) (= '& (:val %))) positional) :seq :nth))))

(defn- check-vector-pattern-input! [ctx pattern members operation]
  (when operation
    (when-let [bad (first (filter #(invalid-position-input? (= :seq operation) %) members))]
      (report! ctx pattern "TSP2345"
               (str "vector destructuring uses " (name operation)
                    ", which does not accept " (t/show bad))))))

(defn bind-pattern
  ([ctx pattern ty] (bind-pattern ctx pattern ty nil))
  ([ctx pattern ty why] (bind-pattern ctx pattern ty why nil))
  ([ctx pattern ty why projection] (bind-pattern ctx pattern ty why projection nil))
  ([ctx pattern ty why projection initializer]
   (binding-syntax! ctx pattern false)
   (case (:op pattern)
     :sym (let [h (check-hint! ctx pattern ty "type" :binding)
                compiler-class (when h (env/hint-class (:file ctx) (env/tag-node pattern)))
                env (:env ctx)
                ;; the compiler believes the hint; keep the inferred type only when it agrees and says more
                use-hint? (and h (or (#{:unknown :any} (:t (t/resolve-t env ty)))
                                     (not (t/sub? env (t/remove-nil env (eff ctx ty)) h))))
                value-type (if use-hint? (hinted-value-type env ty h) ty)
                value-type (cond-> value-type h (vary-meta assoc ::explicit-hint true))
                [c origin path] (if (and projection (not use-hint?)) (track-path ctx projection) [ctx])]
            (when (and *types* (::inlay-hints *observed-position*) (not (:quiet ctx))
                       (not h) (not (env/tag-node pattern)) (:pos pattern) (not (:synthetic pattern))
                       (symbol? (:val pattern)) (not (str/starts-with? (name (:val pattern)) "_"))
                       (= (:file *observed-position*) (get-in ctx [:file :file])))
              ;; The normal observation sink already joins overloaded bodies.
              (swap! *types* conj {::binding true :file (:file *observed-position*)
                                   :ns (get-in ctx [:file :ns]) :pos (:pos pattern) :type value-type}))
            (cond-> (bind c (:val pattern) value-type
                          :why (when (or (not use-hint?)
                                         (and why (t/nilable? (dissoc env :strict-nil) ty)))
                                 why)
                          :hinted (boolean h) :compiler-class compiler-class :declaration pattern
                          :binding-path (if (seq path) path (::diagnostic-path pattern))
                          :initializer (when-not use-hint? initializer))
              origin (remember-projection (:val pattern) origin path)))
     :map (if (= :alpha11 (destructuring/dialect (get-in ctx [:opts :clojure])))
            (alpha-destructure-map ctx pattern ty why projection)
            (legacy-destructure-map ctx pattern ty why projection))
     :vector (let [members (t/members (:env ctx) ty)
                   operation (vector-pattern-operation pattern)
                   _ (check-vector-pattern-input! ctx pattern members operation)
                   position-members (case operation
                                      :seq (mapv #(or (when (or (#{:map :map-of :class} (:t %)) (:java-map-classes %))
                                                        (map-entry-sequence %))
                                                      %)
                                                 members)
                                      :nth (mapv entry-positions members)
                                      members)
                   sequence-positions? (every? #(or (#{:vector :seq} (:kind %)) (= :nil (:t %))) members)
                   [ctx origin path] (if (or sequence-positions? (every? :items members))
                                       (track-path ctx (or projection {:path [] :type ty}))
                                       [ctx])
                   project (fn [path] (when origin {:origin origin :path path}))]
               (loop [ctx ctx, i 0, [p & more] (:children pattern)]
                 (cond (nil? p) ctx
                       (and (= :sym (:op p)) (= '& (:val p)))
                       (recur (bind-pattern ctx (first more) (positional-rest ctx ty i)) i (next more))
                       (and (= :kw (:op p)) (= :as (:val p)))
                       (bind-pattern ctx (first more) ty why (project path))
                       :else
                       (let [step (cond (every? #(contains? (:items %) i) members) i
                                        sequence-positions? {:seq-index i})
                             slot (when step (project (conj path step)))
                             ;; Sequential inputs can have a known binding position
                             ;; even when a stable projection cannot be proved.
                             p (if (and (nil? slot) (= :sym (:op p)))
                                 (assoc p ::diagnostic-path (conj (or (:path projection) []) {:seq-index i}))
                                 p)
                             p (if (and (= :sym (:op p)) (not (:quiet ctx)))
                                 (assoc p ::sequence-members position-members) p)
                             bound (bind-pattern ctx p (positional-type ctx ty i position-members) nil slot)]
                         (recur bound (inc i) more)))))
     ctx)))
