(in-ns 'typespec.check)

(declare ^:private java-callback-return)

(defn- java-objects-null-result [ctx method value]
  (let [env (assoc (:env ctx) :strict-nil true)
        null? (= "isNull" method)]
    (t/with-assumption
     (apply t/union
            (map (fn [member]
                   (case (:t member)
                     :never t/never
                     :nil (t/lit null?)
                     (if (t/may-be-nil-leaf? member) (t/prim :boolean) (t/lit (not null?)))))
                 (t/read-members env value)))
     (t/assumption value))))

(defn- java-objects-fallback-result [ctx method args [source alternative]]
  (let [present (java-required-value ctx source)
        env (assoc (:env ctx) :strict-nil true)]
    (if (some t/may-be-nil-leaf? (t/read-members env source))
      (let [supplier? (= "requireNonNullElseGet" method)
            result (if supplier?
                     (if (= t/nil-t alternative) t/never (or (java-callback-return ctx alternative 0) t/unknown))
                     alternative)]
        (when (and supplier? (or (t/nilable? env alternative) (t/nilable? env result)))
          (report! ctx (second args) "TSP2531" "Objects.requireNonNullElseGet needs a supplier and a non-nil result when the input is nil"))
        (t/union present (java-required-value ctx result)))
      present)))

(defn- java-objects-index-check? [{:keys [declaring name params]}]
  (and (= "java.util.Objects" declaring)
       (= (count params) ({"checkIndex" 2 "checkFromToIndex" 3 "checkFromIndexSize" 3} name))
       (#{"int" "long"} (first params))
       (apply = params)))

(defn- java-objects-index-result [ctx method inputs]
  (let [env (:env ctx)
        int? (= "int" (:ret method))
        low (if int? Integer/MIN_VALUE Long/MIN_VALUE)
        high (if int? Integer/MAX_VALUE Long/MAX_VALUE)
        literal (fn [input]
                  (let [value (:val (t/resolve-t env input))]
                    (when (and (integer? value) (<= low value high)) value)))
        [index parameter length :as known] (mapv literal inputs)
        name (:name method)
        upper (case name
                "checkIndex" (dec' (or parameter high))
                "checkFromToIndex" (min (or parameter high) (or length high))
                "checkFromIndexSize" (-' (or length high) (or parameter 0)))
        exceeds-length? (and (= "checkFromToIndex" name) parameter length (> parameter length))
        invalid? (or (some neg? (keep identity known)) (neg? upper)
                     (and index (> index upper)) exceeds-length?)]
    (if invalid?
      t/never
      (t/with-assumption
       (assoc (if-some [position (or index (when (zero? upper) 0))]
                (if int? (t/lit (int position)) (t/lit (long position)))
                (t/fixed-int-range 0 (inc' upper)))
              :java-boxed-class (if int? "java.lang.Integer" "java.lang.Long"))
       (some t/assumption inputs)))))

(defn- java-null-return-message [method]
  (str (java/short-name (:declaring method)) "." (:name method) " may return null"))

(defn- java-ret [ctx node cname m arg-nodes arg-types]
  (let [nullness (:return-nullness m)
        base (jvm-value-type (:ret m))
        property-default? (and (#{"java.lang.System" "java.util.Properties"} (:declaring m))
                               (= "getProperty" (:name m))
                               (= ["java.lang.String" "java.lang.String"] (:params m)))
        fallback (when property-default? (eff ctx (second arg-types)))
        reflected-class (reflected-class-result ctx node m arg-nodes arg-types)
        empty-collection (when (empty? (:params m))
                           (immutable-empty-java-collection (:declaring m) (:name m) (:ret m)))]
    (cond
      (java-class-cast? m)
      (runtime-cast-result ctx (first arg-nodes) (or (:class-target m) (:ret m)) (first arg-types))

      ;; Decimal captures with no leading zero have no upper bound. JVM
      ;; parsers throw on overflow, so only successful results are positive.
      (and (= :positive-may-overflow (:decimal-text (first arg-types)))
           (= ["java.lang.String"] (:params m))
           (or (and (= "java.lang.Integer" (:declaring m)) (= "parseInt" (:name m)))
               (and (= "java.lang.Long" (:declaring m)) (= "parseLong" (:name m)))))
      (t/with-assumption
       (assoc (t/fixed-int-range 1 (inc' (if (= "int" (:ret m)) Integer/MAX_VALUE Long/MAX_VALUE)))
              :java-boxed-class (:declaring m))
       (t/assumption (first arg-types)))

      reflected-class reflected-class

      empty-collection empty-collection

      (reflective-array-constructor? m)
      (reflected-array-result ctx m arg-nodes arg-types)

      (reflective-array-access? m)
      (reflected-array-access ctx m arg-nodes arg-types)

      (java-pattern-compile? m)
      (java-compiled-pattern ctx arg-types)

      (java-pattern-matcher? m)
      (annotated-java-type "java.util.regex.Matcher" :non-null nil)

      (java-list-of? m)
      (if (:varargs m)
        java-factory-list-type
        (immutable-java-list ctx arg-types))

      (java-list-copy? m)
      (copied-java-list ctx (first arg-nodes) (first arg-types))

      (java-map-of? m)
      (java-map-factory-result ctx (:name m) arg-nodes arg-types false)

      (and (= "clojure.lang.MapEntry" (:declaring m)) (= "create" (:name m))
           (= 2 (count arg-types)))
      (constructed-entry (:declaring m) arg-types)

      (java-map-entry? m)
      (java-map-entry-result ctx arg-types)

      (java-map-of-entries? m)
      (java-map-of-entries-result ctx (first arg-nodes) (first arg-types))

      (java-map-copy? m)
      (java-map-copy-result ctx (first arg-nodes) (first arg-types))

      (and (= "java.util.Collections" (:declaring m)) (= "singletonMap" (:name m)))
      (java-map-factory-result ctx (:name m) arg-nodes arg-types true)

      (java-optional-factory? m)
      (java-optional-factory-result ctx (:name m) (or (first arg-types) t/never))

      (java-stream-factory? m)
      (java-stream-factory-result ctx m (first arg-types))

      (and (= "java.util.Collections" (:declaring m)) (= "singletonList" (:name m)))
      (t/with-assumption (with-java-list-items (annotated-java-type (:ret m) :non-null nil) arg-types)
                         (some t/assumption arg-types))

      (and (= "java.lang.Class" (:declaring m)) (= "forName" (:name m))
           (= ["java.lang.String"] (:params m)))
      (let [^Class cls (t/load-class (:val (first arg-types)))]
        (if (and cls (not (.isPrimitive cls)))
          (class-object-type (.getName cls))
          (annotated-java-type "java.lang.Class" :non-null nil)))

      (and (= "clojure.lang.LazilyPersistentVector" (:declaring m))
           (= "createOwning" (:name m))
           (= ["[Ljava.lang.Object;"] (:params m)))
      (owned-array-vector ctx (first arg-types))

      (java-array-as-list? m)
      (or (array-backed-list ctx (first arg-types))
          (assoc (annotated-java-type (:ret m) :non-null nil) :java-random-access-list? true))

      (and (= "java.util.Arrays" (:declaring m))
           (#{["copyOf" 2] ["copyOf" 3] ["copyOfRange" 3] ["copyOfRange" 4]} [(:name m) (count (:params m))]))
      (or (copied-array ctx m arg-nodes arg-types) (t/platform base (java/short-name (:ret m))))

      (and (= "java.lang.System" (:declaring m)) (= "arraycopy" (:name m))
           (= ["java.lang.Object" "int" "java.lang.Object" "int" "int"] (:params m)))
      (if-let [[i code message] (when (and (not (:guards-disabled? ctx))
                                           (not-any? #{t/never} arg-types)
                                           (every? boolean (map (partial java-arg-ok? ctx) arg-types (:params m))))
                                  (arraycopy-problem ctx arg-types))]
        (do (report! ctx (nth arg-nodes i) code (str "System.arraycopy " message))
            t/never)
        base)

      (and (= "java.security.cert.CertificateFactory" (:declaring m))
           (= "getInstance" (:name m))
           (= (t/lit "X.509") (t/strip (first arg-types))))
      (assoc (annotated-java-type (:ret m) :non-null nil) :java-x509-factory? true)

      (and (= "java.util.Objects" (:declaring m)) (= "requireNonNull" (:name m)))
      (java-required-value ctx (first arg-types))

      (and (= "java.util.Objects" (:declaring m)) (#{"requireNonNullElse" "requireNonNullElseGet"} (:name m)))
      (java-objects-fallback-result ctx (:name m) arg-nodes arg-types)

      (and (= "java.util.Objects" (:declaring m)) (#{"isNull" "nonNull"} (:name m)))
      (java-objects-null-result ctx (:name m) (first arg-types))

      (java-objects-index-check? m)
      (java-objects-index-result ctx m arg-types)

      nullness (annotated-java-type (:ret m) nullness (when (= :nullable nullness) (java-null-return-message m)))
      (if property-default?
        (some t/may-be-nil-leaf? (t/members (:env ctx) fallback))
        (java/nullable-return? cname (:name m) (:params m)))
      (with-meta (t/union base t/nil-t) {:null-return (java-null-return-message m)})
      (:type-variable-nullness m)
      (let [nullness (:type-variable-nullness m)]
        (annotated-java-type (:ret m) nullness (when (= :nullable nullness) (java-null-return-message m))))
      property-default? (t/with-assumption base (t/assumption fallback))
      (#{:nil :any} (:t base)) base
      :else (t/platform base (java/short-name (:ret m))))))

(defn- java-rejected-args [ctx alternatives params]
  (into []
        (keep-indexed (fn [i [members pclass]]
                        (when-not (some #(java-arg-ok? ctx % pclass) members) i)))
        (map vector alternatives params)))

(defn- java-unmatched-argument [ctx alternatives fits]
  (first (keep-indexed
          (fn [i members]
            (when (some (fn [member]
                          (not-any? #(java-arg-ok? ctx member (nth (:params %) i)) fits))
                        members)
              i))
          alternatives)))

(defn- java-parameter-name [class-name]
  (or (some-> ^Class (t/load-class class-name) .getTypeName java/short-name) class-name))

(defn- java-rejection-summary [[params rejected]]
  (str "(" (str/join ", " (map java-parameter-name params)) ") rejects "
       (if (next rejected) "arguments " "argument ")
       (str/join ", " (map inc rejected))))

(defn- report-java-argument-mismatch! [ctx node method-name arg-nodes arg-types fits]
  (let [alternatives (mapv #(t/members (:env ctx) %) arg-types)]
    (if-let [i (java-unmatched-argument ctx alternatives fits)]
      (let [members (remove #(= :nil (:t %)) (nth alternatives i))
            methods (when (and (seq members) (every? #(= :fn (:t %)) members))
                      (distinct (keep #(java/functional-method (nth (:params %) i)) fits)))
            [code message] (when (= 1 (count methods))
                             (some #(functional-argument-problem ctx % (first methods)) members))]
        (if code
          (report! ctx (nth arg-nodes i) code (str method-name " " message))
          (let [parameter-types (distinct (map #(nth (:params %) i) fits))
                actual (t/show (nth arg-types i))
                message (if (next parameter-types)
                          (str "Argument " (inc i) " of " method-name " has type " actual
                               ", expected one of " (str/join ", " (sort (map java-parameter-name parameter-types))))
                          (str actual " is not assignable to " (java/short-name (first parameter-types)) ", "
                               (if (= 1 (count fits)) "the parameter" "a parameter") " of " method-name))]
            (report! ctx (nth arg-nodes i) "TSP2345" message))))
      ;; A union can be accepted by different overloads at runtime.
      (let [rejected (mapv #(java-rejected-args ctx alternatives (:params %)) fits)]
        (when (every? seq rejected)
          (let [closest (->> (map vector (map :params fits) rejected)
                             (sort-by (fn [[params args]] [(count args) params]))
                             (take 2))]
            (report! ctx node "TSP2345"
                     (str "No overload of " method-name " accepts these arguments. "
                          (str/join ". " (map java-rejection-summary closest))))))))))

(defn- ambiguous-direct-callback [ctx arg-nodes arg-types fits]
  (when (and (:java-direct? ctx) (next fits))
    (let [args (mapv vector arg-nodes arg-types)
          callbacks (keep-indexed (fn [i [node ty]]
                                    (when (and (= :fn (:t ty)) (not (env/tag-node node))
                                               (inline-callback? ctx node))
                                      i)) args)]
      (when (= 1 (count callbacks))
        (let [i (first callbacks)
              same-parameters? (fn [j] (apply = (map #(nth (:params %) j) fits)))
              others-fit? (every? (fn [j]
                                    (or (= i j)
                                        (let [[node ty] (nth args j)]
                                          (and (compiler-knows? ctx node)
                                               (same-parameters? j)
                                               (java-arg-ok? ctx ty (nth (:params (first fits)) j))))))
                                  (range (count args)))]
          (when others-fit?
            (when-let [targets (seq (java/ambiguous-functional-targets (map #(nth (:params %) i) fits)))]
              [(nth arg-nodes i) targets])))))))

(defn- check-java-null-arguments! [ctx label arg-nodes arg-types candidates]
  (doseq [[i arg type] (map vector (range) arg-nodes arg-types)
          :when (and (every? #(or (t/primitives (get (:params %) i))
                                 (= :non-null (or (get (:parameter-nullness %) i)
                                                  (get-in % [:generic-inputs i :nullness]))))
                             candidates)
                     (t/nilable? (:env ctx) (eff ctx type)))]
    (report-nullable-local! ctx arg type
                            (str "argument " (inc i) " to " label (if (= t/nil-t type) " is nil" " may be nil")))))

(defn- boxed-numeric-argument? [class-name]
  (#{:int :double} (t/class->prim class-name)))

(defn- persistent-java-contents [ctx node class-name args member]
  (let [env (:env ctx)]
    (if (and (:java-empty-collection? member) (t/sub? env member (t/class-type class-name)))
      (vec (repeat (count args) t/never))
      (case class-name
        ("java.lang.Iterable" "java.util.Collection" "java.util.List" "java.util.Set")
        (when (and (or (= :coll (:t member)) (:java-list-elements member))
                   (t/sub? env member (t/class-type class-name)))
          [(cond
             (= 0 (second (length/bounds member))) t/never
             (and (seq (:items member)) (boxed-numeric-argument? (first args)))
             (let [forms (when (= :vector (:op node)) (:children node))]
               (apply t/union (map-indexed #(boxed-java-value-type ctx (get forms %1) %2) (:items member))))
             :else (member-element member))])

        "java.util.Map"
        (case (:t member)
          :map-of (if (= 0 (:max-count member)) [t/never t/never] [(:k member) (:v member)])
          :map (when (and (:complete-keys? member) (not (:map-index member)))
                 (let [entries (remove (comp #{t/never} val) (concat (:req member) (:opt member)))]
                   [(apply t/union (map (comp literal-type key) entries))
                    (apply t/union (map val entries))]))
          :class (when-let [{:keys [keys values]} (:java-map-content member)]
                   [keys values])
          nil)
        nil))))

(defn- direct-java-construction [ctx node]
  (when (= :list (:op node))
    (let [head (proofs/builtin-head ctx node)
          args (args-of node)
          [target arguments] (if (= 'new head)
                               [(:val (first args)) (rest args)]
                               [(dotted-constructor-symbol head) args])]
      (when (symbol? target)
        (when-let [class-name (t/resolve-class (get-in ctx [:file :imports]) target)]
          {:class class-name :args arguments})))))

(def ^:private empty-java-collection-arities
  {"java.util.ArrayList" #{0}
   "java.util.concurrent.ArrayBlockingQueue" #{1 2}})

(defn- empty-java-collection? [ctx node type]
  (when-let [arities (get empty-java-collection-arities (:name type))]
    (when (::t/exact-jvm-class (meta type))
      (let [{:keys [class args]} (direct-java-construction ctx node)]
        (and (= class (:name type)) (contains? arities (count args)))))))

(defn- fresh-java-collection-element [ctx node type]
  (cond
    (or (identical? node (::fresh-java-argument ctx)) (empty-java-collection? ctx node type)) t/never

    (and (contains? empty-java-collection-arities (:name type)) (= 'doto (proofs/builtin-head ctx node)))
    (let [[receiver & steps] (args-of node)]
      (when (empty-java-collection? ctx receiver type)
        (let [elements (mapv (fn [step]
                               (let [[argument & more] (args-of step)]
                                 (when (and argument (empty? more))
                                   (case (proofs/builtin-head ctx step)
                                     .add (quietly ctx argument)
                                     .addAll (elem-type ctx (quietly ctx argument))
                                     nil))))
                             steps)]
          (when (every? some? elements) (apply t/union elements)))))

    :else nil))

(declare ^:private check-java-generic-argument!)

(defn- check-persistent-java-contents! [ctx node class-name argument actual]
  (let [args (:args argument)]
    (when (seq args)
      (let [env (:env ctx)
            fresh-element (when (and (= :class (:t actual)) (= 1 (count args))
                                     (contains? empty-java-collection-arities (:name actual))
                                     (t/sub? env actual (t/class-type class-name)))
                            (fresh-java-collection-element ctx node actual))
            contents (if fresh-element [[fresh-element]]
                         (mapv #(persistent-java-contents ctx node class-name args %) (t/members env actual)))]
        (when (and (seq contents) (every? #(= (count %) (count args)) contents))
          (doseq [[i values slot] (map vector (range) (apply map vector contents) args)
                  :when (not (#{:super :unbounded} (get (:variance argument) i)))]
            (let [class-name (t/java-argument-class slot)
                  values (apply t/union values)
                  required? (= :non-null (get (:nullness argument) i))
                  variance (get (:variance argument) i)
                  subject (if (= "java.util.Map" (:class argument))
                            (if (zero? i) "A map key" "A map value")
                            "A collection element")
                  node {:pos (:pos node) :display subject}]
              (cond
                (= :null-only variance)
                (assignable! ctx node values (if required? t/never t/nil-t))

                (map? slot)
                (do (when (and required? (t/nilable? env values))
                      (report! ctx node "TSP2531" (str subject " may be nil")))
                    (check-java-generic-argument! ctx node values class-name slot))

                (boxed-numeric-argument? class-name)
                (report-store-problem! ctx node (boxed-class-problems ctx subject node values
                                                                      {:t :class :name class-name} (not required?)))

                :else
                (let [base (t/class-type class-name)]
                  (assignable! ctx node values (if required? base (t/union base t/nil-t)))))))
          true)))))

(defn- java-argument-type [argument]
  (cond-> {:t :class :name (t/java-argument-class argument)}
    (map? argument) (assoc :java-type-args (:args argument))))

(defn- java-bound-problem [env expected i observed]
  (let [variance (get (:variance expected) i)
        bound (get (:args expected) i)
        bound-nullness (get (:nullness expected) i)
        actual-variance (:variance observed)
        actual (:argument observed)
        actual-nullness (:nullness observed)]
    (cond
      (= :unbounded variance) nil
      (nil? actual) {:unchecked? true}
      (= :null-only variance)
      {:message (if (= :non-null bound-nullness) "must be empty" "must contain only nil")}

      (and (= :extends variance) (= "java.lang.Object" bound) (not= :non-null bound-nullness))
      nil

      (and actual-variance (not= actual-variance variance)
           (not (and (= :extends variance) (= :unbounded actual-variance))))
      {:message "has incompatible wildcard variance"}

      :else
      (let [bound-type (java-argument-type bound)
            actual-type (java-argument-type actual)
            [source target] (if (= :super variance) [bound-type actual-type] [actual-type bound-type])
            [source-argument target-argument] (if (= :super variance) [bound actual] [actual bound])
            result (:status (t/sub-result env source target))
            invariant-result (when (nil? variance) (:status (t/sub-result env target source)))
            requires-non-null? (and (not= :super variance) (= :non-null bound-nullness) (= :nullable actual-nullness))
            requires-nullable? (and (not= :extends variance) (= :nullable bound-nullness) (= :non-null actual-nullness))]
        (cond
          (or (= :mismatch result) (= :mismatch invariant-result))
          {:message (str "must " (case variance :extends "extend " :super "be a supertype of " "equal ")
                         (t/show bound-type) ", got " (t/show actual-type))}

          requires-non-null? {:message "must be non-null" :nullness? true}
          requires-nullable? {:message "must accept nil" :nullness? true}
          (or (= :inconclusive result) (= :inconclusive invariant-result)) {:unchecked? true}
          (and (map? source-argument) (map? target-argument))
          (when-let [{:keys [path]}
                     (java/argument-nullness-conflict
                      (:class source-argument)
                      (java-generic-receiver (:class source-argument) (:args source-argument) (:nullness source-argument))
                      target-argument)]
            {:message "has incompatible nullability" :path path :nullness? true}))))))

(defn- java-bound-receiver [member]
  (if-let [bounds (:java-argument-bounds member)]
    (assoc bounds :owner (:class bounds))
    (t/java-receiver-arguments member)))

(defn- check-java-bounds! [ctx node actual expected]
  (let [env (:env ctx)
        owner (:class expected)
        problems (for [member (t/members env actual)
                       :when (not (#{:never :any} (:t member)))
                       :let [observed (when (= :class (:t member))
                                        (java/super-type-arguments (:name member) (java-bound-receiver member) owner))]
                       i (range (count (:args expected)))
                       :let [problem (java-bound-problem env expected i (get observed i))]
                       :when problem]
                   [i problem])
        [i {:keys [message path nullness?]}] (first (remove (comp :unchecked? second) problems))]
    (when-let [assumption (and coverage/*state* (t/assumption actual))]
      (coverage/trusted! ctx assumption))
    (cond
      message (apply report! ctx node "TSP2345"
                     (str (java/short-name owner) " type argument " (str/join "." (into [(inc i)] path)) " " message)
                     (when nullness? [:reasons #{:java-type-argument-nullness}]))
      (seq problems) (report! ctx node "TSP210-01" (str "compatibility not checked: " (java/short-name owner) " type arguments")
                              :severity (if (:strict (:opts ctx)) :error :warning) :reasons #{:java-type-arguments})
      :else (when coverage/*state* (coverage/checked! ctx nil :assignment)))))

(defn- check-java-generic-argument! [ctx node type class-name argument]
  (let [env (:env ctx)
        actual (t/remove-nil env (eff ctx type))
        expected (cond-> (t/class-type class-name) argument (assoc :java-type-args (:args argument)))
        wrong-box (when (boxed-numeric-argument? class-name)
                    (some (fn [member]
                            (when-let [^Class box (t/literal-number-class member)]
                              (when-not (t/sub? env member {:t :class :name class-name})
                                (.getName box))))
                          (t/members env actual)))]
    (cond
      wrong-box
      (report! ctx node "TSP2345"
               (str (java/short-name wrong-box) " cannot be stored as " (java/short-name class-name)))

      (check-persistent-java-contents! ctx node class-name argument actual) nil

      (or (seq (:variance argument))
          (and (seq (:args argument)) (some :java-argument-bounds (t/members env actual))))
      (when-not (:generic-failure actual) (check-java-bounds! ctx node actual argument))

      :else
      (if-let [{:keys [path required]}
               (when argument
                 (some (fn [member]
                         (when (= :class (:t member))
                           (java/argument-nullness-conflict (:name member) (t/java-receiver-arguments member) argument)))
                       (t/members env actual)))]
        (report! ctx node "TSP2345"
                 (str (java/short-name class-name) " type argument " (str/join "." path)
                      (if (= :non-null required) " must be non-null" " must accept nil"))
                 :reasons #{:java-type-argument-nullness})
        (assignable! ctx node actual expected)))))

(defn- parameterized-java-callback [class-name argument]
  (when-let [{:keys [name params ret] :as erased} (when (seq (:args argument))
                                                   (java/functional-method class-name))]
    (when-let [receiver (java/functional-receiver class-name argument)]
      (when-let [method (some #(when (= params (:params %)) %)
                              (java/methods-named class-name name false receiver))]
        (let [inputs (mapv (fn [i]
                             (when-let [{input-class :class :keys [nullness argument]} (get-in method [:generic-inputs i])]
                               (let [nullness (or (get-in method [:parameter-nullness i]) nullness)]
                                 (if (= "java.lang.Object" input-class)
                                   (if (= :non-null nullness) t/some-t t/unknown)
                                   (java-element-type [input-class nullness nil argument] (java/short-name input-class))))))
                           (range (count params)))
              output (:ret method)
              nullness (or (:return-nullness method) (:type-variable-nullness method))
              arguments (:type-arguments method)]
          (cond-> (assoc erased :generic-input-types inputs :receiver receiver)
            (or (not= ret output) nullness (seq arguments))
            (assoc :generic-output {:class output
                                    :nullness nullness
                                    :argument (when (seq arguments)
                                                {:class output :args arguments
                                                 :nullness (:type-argument-nullness method)})})))))))

(defn- check-parameterized-java-callback! [ctx node type class-name argument]
  (when-let [{:keys [params generic-input-types generic-output]} (parameterized-java-callback class-name argument)]
    (doseq [member (t/read-members (:env ctx) type)
            :when (= :fn (:t member))
            :let [arity (t/dispatch-arity (:arities member) (count params))]
            :when arity]
      (doseq [[provided expected] (map vector generic-input-types (concat (:params arity) (repeat (:rest arity))))
              :when (and provided expected)]
        (assignable! ctx node provided expected))
      (when-let [{:keys [class nullness argument]} generic-output]
        (let [result (:ret arity)]
          (when (and (= :non-null nullness) (t/nilable? (:env ctx) (eff ctx result)))
            (report! ctx node "TSP2531" "Java callback result may be nil"))
          (check-java-generic-argument! ctx node result class argument))))))

(defn- check-java-generic-arguments! [ctx arg-nodes arg-types candidates]
  (when (some :generic-inputs candidates)
    (doseq [[i node type] (map vector (range) arg-nodes arg-types)
            :let [[constraint & others]
                  (distinct (map (fn [candidate]
                                   (select-keys (get-in candidate [:generic-inputs i])
                                                [:class :argument :callback-argument :null-only? :alternatives]))
                                 candidates))]
            :when (empty? others)]
      (cond
        (:null-only? constraint)
        (assignable! ctx node type t/nil-t)

        (seq (:alternatives constraint))
        (doseq [argument (sort-by pr-str (:alternatives constraint))]
          (check-java-generic-argument! ctx node type (t/java-argument-class argument) (when (map? argument) argument)))

        :else
        (let [{class-name :class :keys [argument callback-argument]} constraint
              callback-type (or callback-argument argument)
              callback-class (or (:class callback-argument) class-name)]
          (cond
            (and callback-type (some #(= :fn (:t %)) (t/read-members (:env ctx) type))
                 (java/functional-method callback-class))
            (check-parameterized-java-callback! ctx node type callback-class callback-type)

            class-name (check-java-generic-argument! ctx node type class-name argument)))))))

(defn- compiler-java-argument [ctx {:keys [op val] :as node}]
  (or (some-> (compiler-value-class ctx node) t/load-class)
      (case op
        :nil ::java-null
        :str String
        :bool Boolean
        :num (cond (instance? Long val) Long/TYPE
                   (instance? Double val) Double/TYPE
                   :else (class val))
        nil)))

(defn- more-specific-parameters? [left right]
  (and (not= left right)
       (every? true? (map (fn [^Class a ^Class b] (.isAssignableFrom b a)) left right))))

(defn- resolved-reference-signatures [inputs signatures]
  (let [applicable (filterv (fn [[_ params]]
                              (every? true? (map (fn [actual ^Class expected]
                                                  (Reflector/paramArgTypeMatch expected
                                                                               (when-not (= ::java-null actual) actual)))
                                                inputs params)))
                            signatures)]
    (when (every? (fn [[_ params]]
                    (every? true? (map (fn [actual ^Class expected]
                                        (and (not (.isPrimitive expected))
                                             (or (= ::java-null actual)
                                                 (.isAssignableFrom expected ^Class actual))))
                                      inputs params)))
                  applicable)
      (let [maximal (filterv (fn [[_ params]]
                               (not-any? #(more-specific-parameters? (second %) params) applicable))
                             applicable)
            shadowed (remove (set maximal) applicable)]
        ;; Clojure compares candidates in reflection order. This condition
        ;; only reports ambiguity when every maximal candidate beats every
        ;; discarded candidate, so reflection order cannot break the tie.
        (when (and (seq maximal)
                   (every? (fn [[_ inferior]]
                             (every? #(more-specific-parameters? (second %) inferior) maximal))
                           shadowed))
          (mapv first maximal))))))

(defn- resolve-java-overload [ctx arg-nodes candidates]
  (when (and (:java-direct? ctx) (next candidates) (<= (count candidates) 24))
    (let [inputs (mapv #(compiler-java-argument ctx %) arg-nodes)
          signatures (mapv #(vector % (mapv t/load-class (:params %))) candidates)]
      (when (and (every? some? inputs) (every? #(every? some? (second %)) signatures))
        (if-let [[exact & others] (seq (keep (fn [[method params]] (when (= inputs params) method)) signatures))]
          (when (empty? others) [exact])
          (resolved-reference-signatures inputs signatures))))))

(defn- checked-java-overloads* [ctx node label arg-nodes arg-types candidates]
  ;; Clojure calls the JVM descriptor directly, with one array argument for varargs.
  (let [fits (filterv #(= (count arg-nodes) (count (:params %))) candidates)]
    (if (empty? fits)
      (report! ctx node "TSP2554"
               (str label " takes " (str/join " or " (distinct (map #(count (:params %)) candidates)))
                    " argument(s), got " (count arg-nodes)))
      (if-let [[arg targets] (ambiguous-direct-callback ctx arg-nodes arg-types fits)]
        (report! ctx arg "TSP2345"
                 (str label " has more than one matching overload for the Clojure callback ("
                      (str/join ", " targets) "). Use Java parameter tags to select one."))
        (let [argument-ctx (cond-> ctx (next fits) (dissoc :java-direct?))
              resolved (resolve-java-overload ctx arg-nodes fits)
              considered (or resolved fits)
              ok (filterv #(every? boolean (map (partial java-arg-ok? argument-ctx) arg-types (:params %))) considered)]
          (cond
            (next resolved)
            (let [methods (sort-by (juxt :params :declaring :descriptor) resolved)]
              (report! ctx node "TSP7022"
                       (str label " has ambiguous JVM overloads "
                            (str/join ", " (map #(str "(" (str/join ", " (map java/short-name (:params %))) ")")
                                                methods)))
                       :jvm-candidates (mapv #(select-keys % [:declaring :descriptor :params]) methods)))
            (seq ok)
            (do (check-java-null-arguments! argument-ctx label arg-nodes arg-types ok)
                (check-java-generic-arguments! argument-ctx arg-nodes arg-types ok)
                ok)
            :else
            (do (report-java-argument-mismatch! argument-ctx node label arg-nodes arg-types considered)
                considered)))))))
