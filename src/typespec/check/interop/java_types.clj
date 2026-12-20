(in-ns 'typespec.check)

;; ---- Java interop ----

(defn- source-member-class [env member]
  (or (get-in member [:record :class])
      (when (and (= :class (:t member)) (contains? (:source-class-names env) (:name member)))
        (:name member))))

(defn- class-of [ctx ty]
  (let [env (:env ctx)
        [member & alternatives] (remove #(= :nil (:t %)) (t/read-members env ty))
        nominal (fn [member]
                  (or (source-member-class env member)
                      (when (= :class (:t member)) (:name member))))]
    (if (seq alternatives)
      (when-let [cname (nominal member)]
        (when (every? #(= cname (nominal %)) alternatives) cname))
      (case (:t member)
        :brand (class-of ctx (t/brand-base env member))
        :class (:name member)
        :map (get-in member [:record :class])
        :coll (:jvm-class member)
        :prim (or (:java-boxed-class member) (t/prim->class (:name member)))
        :lit (t/prim->class (:name (t/lit-prim (:val member))))
        nil))))

(defn- functional-return-type [ctx {:keys [ret clojure-comparator?]}]
  (cond
    clojure-comparator? (t/union (t/prim :number) (t/prim :boolean))
    (= "void" ret) nil
    ;; Reflector uses Clojure truthiness, while a direct adapter unboxes Boolean.
    (= "boolean" ret) (when (:java-direct? ctx) (t/prim :boolean))
    (= "char" ret) (t/class-type "java.lang.Character")
    (t/primitives ret) (t/union (t/prim :number) (t/class-type "java.lang.Character"))
    :else (t/union (t/class-type ret) t/nil-t)))

(defn- functional-input-type [cname]
  (if (= "java.lang.Object" cname) t/unknown (t/class-type cname)))

(defn- functional-parameter-problem [ctx params arity name]
  (let [env (:env ctx)
        expected (concat (:params arity) (repeat (:rest arity)))
        numeric? #(t/sub? env % (t/prim :number))]
    (some (fn [[i cname target]]
            (let [actual (functional-input-type cname)]
              (when (and target
                         (= :mismatch (:status (t/sub-result env actual target)))
                         (not (and (t/primitives cname) (t/primitives (:as target))
                                   (numeric? actual) (numeric? target))))
                ["TSP2345" (str "passes " (t/show actual) " to callback parameter " i
                               " for " name ", which expects " (t/show target))])))
          (map vector (iterate inc 1) params expected))))

(defn- functional-argument-problem [ctx fn-type {:keys [params name] :as method}]
  (let [n (count params)]
    (if-let [arity (t/dispatch-arity (:arities fn-type) n)]
      (or (functional-parameter-problem ctx params arity name)
          (when-let [expected (functional-return-type ctx method)]
            (let [actual (eff ctx (:ret arity))]
              (when (= :mismatch (:status (t/sub-result (:env ctx) actual expected)))
                ["TSP2345" (str "expects a callback returning " (t/show expected) " for " name ", got " (t/show actual))]))))
      ["TSP2554" (str "expects a callback accepting " n " argument(s) for " name)])))

(defn- java-arg-ok? [ctx a pclass]
  (let [p (if (= "char" pclass)
            (t/union (t/class-type "char") (t/class-type "java.lang.Character"))
            (t/class-type pclass))
        env (:env ctx)
        actual (t/resolve-t env a)
        known-fn? (or (= :fn (:t actual)) (some #(= :fn (:t %)) (:types actual)))
        wrong-box? (and (not (t/primitives pclass)) (#{:int :double} (t/class->prim pclass))
                        (every? (fn [member]
                                  (when-let [boxed (known-number-box member)]
                                    (not= pclass (.getName boxed))))
                                (t/read-members env (t/remove-nil env actual))))
        num? (fn [x] (t/sub? env x (t/prim :number)))]
    (if-let [method (when known-fn? (java/functional-method pclass))]
      (every? (fn [member]
                (if (= :fn (:t member))
                  (nil? (functional-argument-problem ctx member method))
                  (t/sub? env member p)))
              (t/members env (t/remove-nil env actual)))
      (and (not wrong-box?)
           (or (#{:unknown :any} (:t actual))
               (t/sub? env (if (t/primitives pclass) a (t/remove-nil env a)) p)
               (and (num? (t/remove-nil env a)) (num? p)))))))

(defn- java-required-value [ctx value]
  (let [env (assoc (:env ctx) :strict-nil true)
        members (t/members env value)
        present (map #(if (= :any (:t %)) t/some-t (t/non-nil-leaf %)) members)]
    (t/with-assumption (t/non-nil-leaf (apply t/union present)) (t/assumption value))))

(defn- class-object-type [class-name]
  (let [^Class boxed (get primitive-boxes (symbol class-name))
        argument (cond boxed (.getName boxed)
                       (= "void" class-name) "java.lang.Void"
                       :else class-name)]
    (assoc (t/class-type "java.lang.Class")
           :java-class-target class-name
           :java-generic-receiver (java-generic-receiver "java.lang.Class" [argument] nil))))

(defn- exact-class-object ^Class [ctx type]
  (some-> (:java-class-target (t/remove-nil (:env ctx) type)) t/load-class))

(defn- array-rank [^Class cls]
  (if cls (count (take-while #{\[} (.getName cls))) 0))

(defn- exact-array-type [^Class component rank size]
  (let [^Class cls (nth (iterate #(.arrayType ^Class %) component) rank)]
    (cond-> (assoc (t/class-type (.getName cls)) :exact-array? true)
      (some? size) (assoc :array-length size))))

(defn- literal-array-size [member]
  (let [value (:val member)]
    ;; The constructors have different numeric casts. An in-range
    ;; nonnegative size truncates to the same int in both paths.
    (when (and (= :lit (:t member)) (number? value) (<= 0 value Integer/MAX_VALUE))
      (int value))))

(defn- shared-length [lengths]
  (when (and (some? (first lengths)) (apply = lengths))
    (first lengths)))

(declare ^:private numeric-literals ^:private dimension-error)
(declare ^:private reflected-array-access ^:private reflected-array-store)

(defn- reflective-array-constructor? [method]
  (and (= "java.lang.reflect.Array" (:declaring method)) (= "newInstance" (:name method))))

(defn- reflective-array-access? [method]
  (and (= "java.lang.reflect.Array" (:declaring method))
       (or (str/starts-with? (:name method) "get")
           (str/starts-with? (:name method) "set"))))

(defn- reflected-array-result [ctx {:keys [params]} [target-node size-node] [target size-type]]
  (let [component (exact-class-object ctx target)
        scalar? (= "int" (peek params))
        sizes (t/members (:env ctx) size-type)
        rank (if scalar? 1 (shared-length (map :array-length sizes)))
        size (when scalar? (shared-length (map literal-array-size sizes)))
        problem (cond
                  (= Void/TYPE component) [target-node "cannot use void as its component"]
                  (= 0 rank) [size-node "requires at least one dimension"]
                  (and rank (> (+ (array-rank component) rank) 255))
                  [size-node "exceeds the JVM limit of 255 array dimensions"]
                  scalar? (when-let [message (some dimension-error (numeric-literals (:env ctx) size-node size-type))]
                            [size-node (str "cannot use this dimension (" message ")")]))]
    (cond
      problem (do (report! ctx (first problem) "TSP2345" (str "Array.newInstance " (second problem)))
                  t/never)
      (and component rank)
      (t/with-assumption (exact-array-type component rank size)
                         (or (t/assumption target) (t/assumption size-type)))
      :else (t/non-nil-leaf t/unknown))))

(defn- reflected-class-result [ctx node {:keys [name params class-target class-array? declaring]} arg-nodes arg-types]
  (when (= "java.lang.Class" declaring)
    (let [^Class target (when class-target (t/load-class class-target))
          class-value (fn [^Class cls] (if cls (class-object-type (.getName cls)) t/nil-t))
          unknown-class (fn [nullness]
                          (annotated-java-type "java.lang.Class" nullness (str "Class." name " may return null")))]
      (cond
        (and (= "isInstance" name) (= ["java.lang.Object"] params))
        (class-instance-result ctx target (first arg-nodes) (first arg-types))

        (and target (= "isAssignableFrom" name) (= ["java.lang.Class"] params))
        (when-let [^Class source (exact-class-object ctx (first arg-types))]
          (t/with-assumption (t/lit (.isAssignableFrom target source)) (t/assumption (first arg-types))))

        (empty? params)
        (case name
          ("getComponentType" "componentType")
          (cond
            target (class-value (.getComponentType target))
            (true? class-array?) (unknown-class :non-null)
            (false? class-array?) t/nil-t
            :else (unknown-class :nullable))

          "getSuperclass"
          (if target (class-value (.getSuperclass target)) (unknown-class :nullable))

          "arrayType"
          (cond
            (or (= Void/TYPE target) (= 255 (array-rank target)))
            (do (report! ctx node "TSP2345"
                         (str "Class.arrayType cannot create an array class with component " class-target))
                t/never)
            target (class-value (.arrayType target))
            :else (assoc (unknown-class :non-null) :java-class-array? true))

          ("getName" "getTypeName" "getCanonicalName" "getSimpleName")
          (let [fallback (if (= "getCanonicalName" name)
                           (annotated-java-type "java.lang.String" :nullable "Class.getCanonicalName may return null")
                           (annotated-java-type "java.lang.String" :non-null nil))]
            (if target
              (try
                (t/lit (case name
                         "getName" (.getName target)
                         "getTypeName" (.getTypeName target)
                         "getCanonicalName" (.getCanonicalName target)
                         "getSimpleName" (.getSimpleName target)))
                (catch LinkageError _ fallback)
                (catch SecurityException _ fallback))
              fallback))

          "isArray" (cond
                      target (t/lit (.isArray target))
                      (some? class-array?) (t/lit class-array?)
                      :else (t/prim :boolean))
          "isPrimitive" (if target (t/lit (.isPrimitive target)) (t/prim :boolean))
          nil)))))

(defn- class-object-target [ctx type]
  (let [targets (into #{}
                      (comp (remove #(= :nil (:t %)))
                            (map (fn [member]
                                   (or (:java-class-target member)
                                       (let [{:keys [owner args]} (t/java-receiver-arguments member)]
                                         (when (= "java.lang.Class" owner)
                                           (t/java-argument-class (first args))))))))
                      (t/read-members (:env ctx) type))]
    (when (= 1 (count targets)) (first targets))))

(defn- runtime-cast-result [ctx node class-name value]
  (if (or (nil? class-name) (= "java.lang.Object" class-name))
    value
    (let [members (t/read-members (assoc (:env ctx) :strict-nil true) value)
          accepted (when-not (or (t/primitives class-name) (= "void" class-name))
                     (keep #(some-> (first (instance-parts ctx class-name %)) (dissoc :platform)) members))
          result (apply t/union (if (some t/may-be-nil-leaf? members) t/nil-t t/never) accepted)]
      (when (and (= t/never result) (not= t/never value))
        (report! ctx node "TSP2345" (str "cannot cast " (t/show value) " to " (java/short-name class-name))))
      (t/with-assumption result (t/assumption value)))))

(defn- java-class-cast? [method]
  (and (= "java.lang.Class" (:declaring method)) (= "cast" (:name method))))

(defn- java-list-of? [method]
  (and (= "java.util.List" (:declaring method)) (= "of" (:name method))))

(defn- java-list-copy? [method]
  (and (= "java.util.List" (:declaring method)) (= "copyOf" (:name method))
       (= ["java.util.Collection"] (:params method))))

(defn- java-map-of? [method]
  (and (= "java.util.Map" (:declaring method)) (= "of" (:name method))))

(defn- java-map-copy? [method]
  (and (= "java.util.Map" (:declaring method)) (= "copyOf" (:name method))
       (= ["java.util.Map"] (:params method))))

(defn- java-map-entry? [method]
  (and (= "java.util.Map" (:declaring method)) (= "entry" (:name method))
       (= ["java.lang.Object" "java.lang.Object"] (:params method))))

(defn- java-map-of-entries? [method]
  (and (= "java.util.Map" (:declaring method)) (= "ofEntries" (:name method))
       (= ["[Ljava.util.Map$Entry;"] (:params method))))

(defn- known-java-map-key [type]
  (case (:t type)
    :nil [:nil]
    :lit (let [value (:val type)]
           (cond
             (string? value) [:string value]
             (keyword? value) [:keyword value]
             (boolean? value) [:boolean value]
             (number? value)
             (when-let [boxed (known-number-box type)]
               (cond
                 (#{Byte Short Integer Long} boxed) [(.getName boxed) value]
                 ;; Clojure's type joins collapse the two signed zeros.
                 (and (= Double boxed) (not (zero? value))) [:double (Double/doubleToLongBits value)]
                 (and (= Float boxed) (not (zero? value))) [:float (Float/floatToIntBits value)]))))
    nil))

(defn- java-map-content-lookup [ctx member key-type]
  (when-let [{:keys [values entries]} (:java-map-content member)]
    (if (= t/never values)
      {:type t/never :optional? true}
      (let [keys (mapv known-java-map-key (mapcat expand-boolean (t/read-members (:env ctx) key-type)))
            complete? (and entries (every? some? keys))]
        {:type (if complete? (apply t/union (keep entries keys)) values)
         :optional? (or (not complete?) (not-every? #(contains? entries %) keys))}))))

(defn- java-map-pair-content [pairs]
  (let [keys (mapv first pairs)
        encoded (mapv known-java-map-key keys)
        values (mapv #(dissoc (second %) :fresh) pairs)]
    {:keys (apply t/union keys)
     :values (apply t/union values)
     :entries (when (every? some? encoded) (zipmap encoded values))}))

(defn- java-map-content-type [content lower upper]
  (length/with-bounds (assoc (annotated-java-type "java.util.Map" :non-null nil) :java-map-content content)
                      lower upper))

(defn- java-map-content-entry [member]
  (when-let [{:keys [keys values]} (:java-map-content member)]
    (if (= t/never values)
      t/never
      (assoc (annotated-java-type "java.util.Map$Entry" :non-null nil) :java-entry-items [keys values]))))

(defn- java-map-factory-result [ctx name nodes inputs nullable?]
  (let [args (if nullable? inputs (mapv (partial java-required-value ctx) inputs))
        pairs (partition 2 args)
        entries (mapv (comp known-java-map-key first) pairs)
        duplicate (when-not nullable?
                    (first (keep-indexed (fn [i key]
                                           (when (and key (some #{key} (subvec entries 0 i))) i))
                                         entries)))]
    (cond
      (some #{t/never} args) t/never
      (some? duplicate)
      (do (report! ctx (nth nodes (* 2 duplicate)) "TSP2345" (str "Map." name " cannot use a duplicate key")) t/never)
      :else
      (t/with-assumption
       (java-map-content-type (assoc (java-map-pair-content pairs) :unmodifiable? (not nullable?))
                              (count entries) (count entries))
       (some t/assumption inputs)))))

(defn- constructed-entry [cname args]
  ;; Unlike Map.entry, both constructors allow null keys and values.
  ;; SimpleEntry is mutable, so its initial value cannot be retained.
  (let [items (mapv #(dissoc % :fresh) args)]
    (t/with-assumption
     (vary-meta
      (if (= "clojure.lang.MapEntry" cname)
        (assoc (apply t/map-entry-type items) :jvm-class cname)
        (assoc (t/class-type cname) :java-entry-items items))
      assoc ::t/exact-jvm-class true)
     (some t/assumption args))))

(defn- java-map-entry-result [ctx args]
  (let [items (mapv #(dissoc (java-required-value ctx %) :fresh) args)]
    (if (some #{t/never} items)
      t/never
      (t/with-assumption
       (assoc (annotated-java-type "java.util.Map$Entry" :non-null nil) :java-entry-items items)
       (some t/assumption args)))))

(defn- java-map-of-entries-result [ctx node source]
  (let [env (assoc (:env ctx) :strict-nil true)
        source (java-required-value ctx source)
        vector-node (when (= 'into-array (proofs/builtin-head ctx node)) (last (args-of node)))
        forms (when (and (= :vector (:op vector-node)) (<= (count (:children vector-node)) 64))
                (:children vector-node))
        items (when forms (:items (quietly ctx vector-node)))
        present (mapv (partial java-required-value ctx) items)
        [size & other-sizes] (distinct (map :array-length (t/read-members env source)))
        size (when (empty? other-sizes) size)]
    (when-let [i (first (keep-indexed #(when (t/nilable? env %2) %1) items))]
      (report! ctx (nth forms i) "TSP2531" "Map.ofEntries requires non-nil entries"))
    (doseq [[form entry] (map vector forms present)
            [field value] (map vector ["key" "value"] (immutable-entry-items entry))
            :when (t/nilable? env value)]
      (report! ctx form "TSP2531" (str "Map.ofEntries requires a non-nil " field)))
    (t/with-assumption
     (cond
       (or (= t/never source) (some #{t/never} present)) t/never
       (and (some? items) (every? immutable-entry-items present))
       (java-map-factory-result ctx "ofEntries" (mapcat #(repeat 2 %) forms) (mapcat immutable-entry-items present) false)
       (= 0 size) (java-map-factory-result ctx "ofEntries" [] [] false)
       :else
       (let [opaque (t/non-nil-leaf t/unknown)]
         (java-map-content-type {:keys opaque :values opaque :unmodifiable? true} (or size 0) size)))
     (t/assumption source))))

(defn- java-map-copy-source [member]
  (cond
    (:java-map-content member) [(:java-map-content member) (length/bounds member)]
    (:java-empty-collection? member) [(java-map-pair-content []) [0 0]]
    (and (= :map (:t member)) (:complete-keys? member) (not (:map-index member)))
    (let [optional (remove (comp #{t/never} val) (:opt member))
          pairs (map (fn [[k v]]
                       [(cond-> (literal-type k) (number? k) (assoc :ambiguous-number-box? true)) v])
                     (concat (:req member) optional))
          lower (count (:req member))]
      [(cond-> (java-map-pair-content pairs) (seq optional) (dissoc :entries))
       [lower (+ lower (count optional))]])
    (= :map-of (:t member)) [{:keys (:k member) :values (:v member)} (length/bounds member)]
    :else [{:keys (or (java-map-entry-type member 0) t/unknown)
            :values (or (java-map-value-type member) t/unknown)} (length/bounds member)]))

(defn- java-map-copy-result [ctx node source]
  (let [env (assoc (:env ctx) :strict-nil true)
        parts (map java-map-copy-source (remove #(= :nil (:t %)) (t/read-members env source)))
        nullable-content? (fn [[{:keys [keys values]} [_ upper]]]
                            (and (not= 0 upper) (or (t/nilable? env keys) (t/nilable? env values))))]
    (when (some nullable-content? parts)
      (report! ctx node "TSP2531" "Map.copyOf source may contain nil keys or values"))
    (t/with-assumption
     (apply t/union
            (for [[{:keys [keys values entries]} [lower upper]] parts
                  :let [key-type (java-required-value ctx keys)
                        value-type (java-required-value ctx values)
                        entries (some-> entries (update-vals #(java-required-value ctx %)))
                        possible? (and (not= t/never key-type) (not= t/never value-type))]]
              (cond
                (= 0 upper) (java-map-content-type (assoc (java-map-pair-content []) :unmodifiable? true) 0 0)
                (or (contains? entries [:nil]) (some #{t/never} (vals entries))) t/never
                possible? (java-map-content-type {:keys key-type :values value-type :entries entries :unmodifiable? true}
                                                 lower upper)
                (pos? lower) t/never
                :else (java-map-content-type (assoc (java-map-pair-content []) :unmodifiable? true) 0 0))))
     (t/assumption source))))

(defn- java-array-as-list? [method]
  (and (= "java.util.Arrays" (:declaring method)) (= "asList" (:name method))
       (= ["[Ljava.lang.Object;"] (:params method))))

(defn- java-optional-factory? [method]
  (and (= "java.util.Optional" (:declaring method))
       (#{["empty" []] ["of" ["java.lang.Object"]] ["ofNullable" ["java.lang.Object"]]}
        [(:name method) (:params method)])))

(defn- java-optional-result [ctx presence value]
  (assoc (annotated-java-type "java.util.Optional" :non-null nil)
         :java-optional {:presence presence :value (dissoc (java-required-value ctx value) :fresh)}))

(defn- java-optional-factory-result [ctx name input]
  (let [value (java-required-value ctx input)
        presence (cond
                   (or (= "empty" name) (= t/never value)) :empty
                   (= "of" name) :present
                   (some t/may-be-nil-leaf? (t/read-members (assoc (:env ctx) :strict-nil true) input)) :maybe
                   :else :present)]
    (if (and (= "of" name) (= :empty presence))
      t/never
      (t/with-assumption (java-optional-result ctx presence (if (= :empty presence) t/never value))
                         (t/assumption input)))))

(defn- java-optional-facts [ctx member]
  (when (and (= :class (:t member)) (= "java.util.Optional" (:name member)))
    (or (:java-optional member)
        (let [argument (java-super-argument-info member "java.util.Optional" 0)]
          {:presence :maybe
           :value (java-required-value ctx (java-element-type argument (some-> (first argument) java/short-name)))}))))

(defn- java-stream-result [element lower upper]
  (length/with-bounds
   (assoc (annotated-java-type "java.util.stream.Stream" :non-null nil)
          :java-element-value (if (= 0 upper) t/never (dissoc element :fresh)))
   lower upper))

(defn- java-optional-stream [{:keys [presence value]}]
  (java-stream-result value (if (= :present presence) 1 0) (if (= :empty presence) 0 1)))

(defn- java-stream-factory? [method]
  (and (= "java.util.stream.Stream" (:declaring method))
       (#{["empty" []] ["ofNullable" ["java.lang.Object"]]
          ["of" ["java.lang.Object"]] ["of" ["[Ljava.lang.Object;"]]} [(:name method) (:params method)])))

(defn- java-stream-factory-result [ctx {:keys [name params]} value]
  (t/with-assumption
   (case [name params]
     ["empty" []] (java-stream-result t/never 0 0)
     ["of" ["java.lang.Object"]] (java-stream-result value 1 1)
     ["ofNullable" ["java.lang.Object"]]
     (java-optional-stream (java-optional-facts ctx (java-optional-factory-result ctx "ofNullable" value)))
     (apply t/union
            (for [member (t/read-members (:env ctx) (java-required-value ctx value))]
              (if (= :never (:t member))
                t/never
                (let [[lower upper] (if (array-component member) (sequence-member-bounds member) [0 nil])]
                  (java-stream-result (array-read-type member) lower upper))))))
   (t/assumption value)))

(defn- java-pattern-compile? [method]
  (and (= "java.util.regex.Pattern" (:declaring method)) (= "compile" (:name method))))

(defn- java-pattern-matcher? [method]
  (and (= "java.util.regex.Pattern" (:declaring method)) (= "matcher" (:name method))
       (= ["java.lang.CharSequence"] (:params method))))

(defn- java-compiled-pattern [ctx [source flags]]
  (let [text (:val (t/resolve-t (:env ctx) source))
        mask (if flags (:val (t/resolve-t (:env ctx) flags)) 0)
        facts (when (and (string? text) (integer? mask) (<= Integer/MIN_VALUE mask Integer/MAX_VALUE))
                (regex/capture-facts text mask))]
    (if (= t/nil-t source)
      t/never
      (merge (annotated-java-type "java.util.regex.Pattern" :non-null nil) facts))))

(def ^:private java-factory-list-type
  (assoc (annotated-java-type "java.util.List" :non-null nil)
         :java-random-access-list? true :java-factory-list? true))

(defn- immutable-java-list [ctx inputs]
  (let [items (mapv (partial java-required-value ctx) inputs)]
    (if (some #{t/never} items)
      t/never
      (t/with-assumption
       (with-java-list-items java-factory-list-type items)
       (some t/assumption inputs)))))

(defn- copied-java-list [ctx node source]
  (let [env (assoc (:env ctx) :strict-nil true)
        members (remove #(= :nil (:t %)) (t/read-members env source))
        elements (keep (fn [member]
                         (when-not (= 0 (second (sequence-member-bounds member)))
                           (member-element member))) members)
        nullable-elements? (some (fn [element] (some #(= :nil (:t %)) (t/read-members env element))) elements)]
    (if nullable-elements?
      (report! ctx node "TSP2531" "List.copyOf source may contain nil elements")
      (when (seq elements) (assignable! ctx node (apply t/union elements) t/some-t)))
    (t/with-assumption
     (apply t/union
            (for [member members
                  :let [[lower upper] (sequence-member-bounds member)
                        items (ordered-list-items member)
                        element (java-required-value ctx (member-element member))]]
              (cond
                (= 0 upper) (with-java-list-items java-factory-list-type [])
                items (immutable-java-list ctx items)
                (and (= t/never element) (pos? lower)) t/never
                (= t/never element) (with-java-list-items java-factory-list-type [])
                :else (length/with-bounds (assoc java-factory-list-type :java-list-elements element) lower upper))))
     (t/assumption source))))

(defn- owned-array-vector [ctx source]
  (let [members (t/members (:env ctx) source)]
    (t/with-assumption
     (apply t/union
            (for [member members
                  :let [component (array-component member)
                        [lower upper] (if component (sequence-member-bounds member) [0 nil])
                        element (cond
                                  (= 0 upper) t/never
                                  (or (nil? component) (= Object component)) t/unknown
                                  :else (array-read-type member))]]
              (length/with-bounds {:t :coll :kind :vector :of element
                                   :jvm-class "clojure.lang.IPersistentVector"}
                                  lower upper)))
     (t/assumption source))))

(defn- array-backed-list [ctx source]
  (let [members (remove #(= :nil (:t %)) (t/members (:env ctx) source))
        components (mapv array-component members)]
    (when (and (seq members) (every? #(and % (not (.isPrimitive ^Class %))) components))
      (t/with-assumption
       (apply t/union
              (map (fn [member ^Class component]
                     (let [class-name (.getName component)
                           exact? (or (:exact-array? member) (fixed-array-component? component))
                           [lower upper] (sequence-member-bounds member)]
                       (length/with-bounds
                        (cond-> (assoc (annotated-java-type "java.util.List" :non-null nil) :java-random-access-list? true)
                          (not= "java.lang.Object" class-name)
                          (assoc :java-element-class class-name :java-element-nullness :nullable)
                          exact? (assoc :java-known-args [class-name])
                          (not exact?) (assoc :java-element-upper-bound class-name))
                        lower upper)))
                   members components))
       (t/assumption source)))))

(declare ^:private known-array-length-bounds ^:private array-argument-status)

(defn- copied-array-index-bounds [ctx index]
  (when-not (:guards-disabled? ctx)
    (when-let [[lo hi :as bounds] (fixed-integer-bounds ctx index)]
      (when (<= Integer/MIN_VALUE lo hi Integer/MAX_VALUE) bounds))))

(defn- copied-array-length-bounds [method [from-lo from-hi :as start] [to-lo to-hi]]
  (when start
    (if (= "copyOf" method)
      (when (<= 0 from-hi) [(max 0 from-lo) from-hi])
      ;; With a negative end, Java's int subtraction can wrap to a positive size.
      (when (and to-lo (<= 0 from-hi) (<= Integer/MIN_VALUE (- to-lo from-hi)))
        [(max 0 (- to-lo from-hi)) (- to-hi (max 0 from-lo))]))))

(defn- copied-array [ctx {:keys [name params ret]} arg-nodes [source start end :as arg-types]]
  (when-let [^Class parameter (t/load-class (first params))]
    (let [destination? (= "java.lang.Class" (peek params))
          destination (when destination? (exact-class-object ctx (peek arg-types)))
          members (remove #(= :nil (:t %)) (t/members (:env ctx) source))
          known? (and (not destination?) (seq members)
                      (every? (fn [member]
                                (and (= :class (:t member))
                                     (when-let [^Class actual (t/load-class (:name member))]
                                       (.isAssignableFrom parameter actual))))
                              members))
          int-literal (fn [type]
                        (let [value (:val (t/strip type))]
                          (when (and (integer? value) (<= 0 value Integer/MAX_VALUE)) (int value))))
          from (int-literal start)
          to (int-literal end)
          size (if (= "copyOf" name) from (when (and from to (<= from to)) (- to from)))
          [start-lower start-upper :as start-bounds] (copied-array-index-bounds ctx start)
          range-copy? (= "copyOfRange" name)
          end-bounds (when range-copy? (copied-array-index-bounds ctx end))
          source-maxima (when (and range-copy? start-bounds) (map (comp second known-array-length-bounds) members))
          source-maximum (when (and (seq source-maxima) (every? some? source-maxima)) (apply max source-maxima))
          source-too-short? (and source-maximum (> start-lower source-maximum))
          valid-start (if (and source-maximum (not source-too-short?))
                        [start-lower (min start-upper source-maximum)]
                        start-bounds)
          [lower upper] (if (some? size) [size size] (copied-array-length-bounds name valid-start end-bounds))
          results (cond
                    destination [(assoc (t/class-type (.getName destination)) :exact-array? true)]
                    known? members
                    :else [(t/class-type ret)])]
      (cond
        (and destination (not (.isAssignableFrom parameter destination)))
        (do (report! ctx (peek arg-nodes) "TSP2345"
                     (str "Arrays." name " requires a reference array class for the destination"))
            t/never)
        (and upper (neg? upper))
        (do (report! ctx (nth arg-nodes 2) "TSP2345" "Arrays.copyOfRange end precedes start") t/never)
        (and start-upper (neg? start-upper))
        (do (report! ctx (second arg-nodes) "TSP2345"
                     (if (= "copyOf" name)
                       "Arrays.copyOf requires a nonnegative length"
                       "Arrays.copyOfRange requires a nonnegative start")) t/never)
        source-too-short?
        (do (report! ctx (second arg-nodes) "TSP330-02"
                     "Arrays.copyOfRange start exceeds the source array length") t/never)
        :else
        (t/with-assumption
         (apply t/union
                (for [member results]
                  (cond-> (annotated-java-type (:name member) :non-null nil)
                    (:exact-array? member) (assoc :exact-array? true)
                    (and lower (= lower upper)) (assoc :array-length lower)
                    (and lower (not= lower upper)) (length/with-bounds lower upper))))
         (some t/assumption arg-types))))))

(defn- arraycopy-component-kinds [members]
  (let [kinds (into #{} (map (fn [member]
                              (when-let [^Class component (array-component member)]
                                (if (.isPrimitive component) component Object)))) members)]
    (when (and (seq kinds) (not (contains? kinds nil))) kinds)))

(defn- arraycopy-range-outside? [members [start] [size]]
  (when (and start size (seq members))
    ;; On normal returns, both terms are nonnegative. Adding as longs keeps
    ;; the sum of two JVM int arguments from wrapping.
    (let [end (+ (long (max 0 start)) (long (max 0 size)))]
      (every? #(some-> (known-array-length-bounds %) second (< end)) members))))

(defn- arraycopy-receiver-problem [members index side]
  (let [nil-member? #(= :nil (:t %))
        nonarray? (fn [member]
                    (or (and (::t/exact-jvm-class (meta member)) (not (array-component member)))
                        (and (= :prim (:t member)) (scalar-primitives (:name member)))
                        (and (#{:class :coll :map :map-of :lit} (:t member))
                             (= :mismatch (array-argument-status member)))))]
    (when (seq members)
      (cond
        (every? nil-member? members)
        [index "TSP2531" (str side " array is nil")]
        (every? #(or (nil-member? %) (nonarray? %)) members)
        [index "TSP2345" (str side " must be a JVM array")]))))

(defn- arraycopy-problem [ctx [source source-position destination destination-position length]]
  (let [env (:env ctx)
        sources (t/members env (eff ctx source))
        destinations (t/members env (eff ctx destination))
        source-kinds (arraycopy-component-kinds sources)
        destination-kinds (arraycopy-component-kinds destinations)
        source-start (copied-array-index-bounds ctx source-position)
        destination-start (copied-array-index-bounds ctx destination-position)
        size (copied-array-index-bounds ctx length)
        negative? #(some-> % second neg?)]
    (or (arraycopy-receiver-problem sources 0 "source")
        (arraycopy-receiver-problem destinations 2 "destination")
        (cond
          (and source-kinds destination-kinds (not-any? destination-kinds source-kinds))
          [2 "TSP2345" "source and destination array component types are incompatible"]
          (negative? source-start) [1 "TSP330-02" "requires a nonnegative source position"]
          (negative? destination-start) [3 "TSP330-02" "requires a nonnegative destination position"]
          (negative? size) [4 "TSP330-02" "requires a nonnegative length"]
          (arraycopy-range-outside? sources source-start size)
          [1 "TSP330-02" "source range exceeds the source array length"]
          (arraycopy-range-outside? destinations destination-start size)
          [3 "TSP330-02" "destination range exceeds the destination array length"]))))
