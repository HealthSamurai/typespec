(in-ns 'typespec.check)

(defn- exact-sequence-length [member]
  (let [n (case (:t member)
            :nil 0
            (:coll :prim) (when (or (= :coll (:t member)) (= :string (:name member)))
                            (let [[lo hi] (length/bounds member)] (when (= lo hi) lo)))
            :class (:array-length member)
            :lit (literal-string-size member)
            nil)]
    (when (and (integer? n) (<= 0 n Integer/MAX_VALUE)) n)))

(defn- count-result-type [env member]
  (when-not (or (:platform member) (= :sequential (:kind member)))
    (let [[lower upper] (if-let [map-shape (t/map-length member)]
                          (length/bounds map-shape)
                          (when (or (#{:coll :nil} (:t member))
                                    (and (= :class (:t member)) (length/constrained? member)
                                         (= :proved (:status (t/sub-result env member t/count-input-type))))
                                    (= :string (:name member))
                                    (some? (literal-string-size member))
                                    (some? (:array-length member)))
                            (sequence-member-bounds member)))
          upper (or upper (when (and (= :string (:name member)) (pos? lower))
                            Integer/MAX_VALUE))]
      (when (and (integer? lower) (integer? upper) (<= 0 lower upper Integer/MAX_VALUE))
        (if (= lower upper)
          (t/lit (int lower))
          (t/fixed-int-range lower (inc upper)))))))

(defn- checked-count [ctx source]
  (let [env (:env ctx)
        counts (mapv (partial count-result-type env) (t/members env source))]
    (when (every? some? counts)
      (t/with-assumption (apply t/union counts) (t/assumption source)))))

(defn- known-empty-result [member]
  (let [class-name (:jvm-class member)]
    (when-not (or (:platform member) (:java-map-classes member) (:java-map-content member)
                  (and class-name (not (str/starts-with? class-name "clojure.lang."))))
      (when-let [[lower upper]
                 (cond
                   (#{:map :map-of} (:t member))
                   (length/bounds (t/map-length (cond-> member (:map-index member) (dissoc :complete-keys?))))

                   (or (= :nil (:t member))
                       (and (= :coll (:t member)) (#{:vector :seq :set} (:kind member)))
                       (= :string (:name member)) (some? (literal-string-size member)))
                   (sequence-member-bounds member)

                   (and (= :class (:t member)) (str/starts-with? (:name member) "["))
                   (known-array-length-bounds member))]
        (cond
          (= 0 upper) (t/lit true)
          (pos? lower) (t/lit false))))))

(defn- empty-test-result [ctx arg source fallback]
  (if (or (:platform source) (not (stable-empty-test? ctx)))
    fallback
    (let [[member & others :as members] (t/members (:env ctx) (eff ctx source))]
      (if-let [bad (some #(when (invalid-count-or-seq? %) %) members)]
        (do (report! ctx arg "TSP2345" (str "empty? cannot sequence " (t/show bad))) fallback)
        (let [result (known-empty-result member)]
          (if (and result (every? #(= result (known-empty-result %)) others))
            (t/with-assumption result (t/assumption source))
            fallback))))))

(defn- bounded-array-constructor-sizes [ctx head source]
  (when (and (not (:guards-disabled? ctx))
             (proofs/stable-proof-var? (:env ctx) (symbol "clojure.core" (name head))))
    (when-let [[lo hi] (fixed-integer-bounds ctx source)]
      ;; Numeric allocation uses a JVM int. Negative lengths cannot return an array.
      (when (<= Integer/MIN_VALUE lo hi Integer/MAX_VALUE)
        (when (<= 0 hi) [(max 0 lo) hi])))))

(defn- sized-array-source [member]
  (when-not (or (:platform member) (:java-map-classes member) (:java-map-content member))
    (if-let [map-size (t/map-length (cond-> member (:map-index member) (dissoc :complete-keys?)))]
      (length/bounds map-size)
      (when (or (#{:nil :coll} (:t member)) (= :string (:name member))
                (some? (literal-string-size member)) (array-component member))
        (sequence-member-bounds member)))))

(defn- bounded-array-source-sizes [ctx head source]
  (when (proofs/stable-collection-callable? ctx (symbol "clojure.core" (name head)))
    (let [bounds (mapv sized-array-source (t/members (:env ctx) source))]
      (when (and (seq bounds) (every? (fn [[lo hi]] (and hi (<= 0 lo hi Integer/MAX_VALUE))) bounds))
        [(apply min (map first bounds)) (apply max (map second bounds))]))))

(defn- check-array-initializer! [ctx head site input size sized?]
  (let [env (:env ctx)
        element (case head
                  boolean-array (t/prim :boolean)
                  char-array (t/class-type "java.lang.Character")
                  (t/prim :number))
        fill-box (case head byte-array Byte short-array Short nil)
        forms (when (= :vector (:op site)) (:children site))]
    (doseq [member (t/members env input)]
      (let [member (or (map-entry-sequence member) member)
            sequence? (or (= :coll (:t member)) (array-component member)
                          (string? (:val member)) (= :string (:name member)))
            n (when (integer? size) size)]
        (cond
          (and sequence? (not= 0 n))
          (let [items (:items member)
                selected (cond
                           items (if n (take n items) items)
                           (= 0 (second (sequence-member-bounds member))) []
                           :else [(elem-type ctx member)])]
            (when-let [[i bad] (first (keep-indexed
                                       (fn [i item]
                                         (when (or (= :nil (:t item))
                                                   (= :mismatch (:status (t/sub-result env item element))))
                                           [i item]))
                                       selected))]
              (report! ctx (or (get forms i) site) "TSP2345"
                       (str head " expects elements of type " (t/show element) ", got " (t/show bad)))))

          (and sized? (not sequence?) (not= :nil (:t member))
               (or (unsupported-sequence-member ctx member)
                   (= "java.lang.Character" (:name member)))
               (or (= :mismatch (:status (t/sub-result env member element)))
                   (and fill-box (known-number-box member) (not= fill-box (known-number-box member)))))
          (report! ctx site "TSP2345" (str head " cannot use " (t/show member) " as a fill value")))))))

(defn- constructor-size [member sized?]
  ;; One-argument constructors call Number.intValue. With an initializer,
  ;; Clojure checks the int conversion before invoking the JVM method.
  (let [value (:val member)]
    (if (number? value)
      (when-not (and sized? (numeric-coercion-error int value))
        (let [n (if sized? (int value) (.intValue ^Number value))]
          (when-not (neg? n) n)))
      (when-not sized? (exact-sequence-length member)))))

(defn- array-constructor-result [ctx node head [size initializer] types]
  (let [source (first types)
        class-name (builtins/array-constructors head)
        primitive? (not= 'object-array head)
        expected-size (t/prim :number)]
    (cond
      (not (or (= 1 (count types)) (and primitive? (= 2 (count types)))))
      (do (report! ctx node "TSP2554" (str head " expects " (if primitive? "one or two arguments" "one argument")))
          t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [members (t/members (:env ctx) source)
            sized? (= 2 (count types))
            n (shared-length (map #(constructor-size % sized?) members))
            [lo hi :as bounds] (when (nil? n)
                                 (or (bounded-array-constructor-sizes ctx head source)
                                     (when-not sized? (bounded-array-source-sizes ctx head source))))
            exact (or n (when (= lo hi) lo))]
        (when-let [invalid (some #(when (and (number? (:val %)) (nil? (constructor-size % sized?)))
                                    (:val %))
                                 members)]
          (report! ctx size "TSP2345" (str head " cannot allocate an array of size " invalid)))
        (when primitive?
          (check-array-initializer! ctx head (if sized? initializer size)
                                    (if sized? (second types) source) exact sized?))
        (if sized?
          (assignable! ctx size source expected-size)
          (when-let [bad (some #(when-not (t/sub? (:env ctx) % expected-size)
                                (or (unsupported-sequence-member ctx %)
                                    (when (= "java.lang.Character" (:name %)) %)))
                               members)]
            (report! ctx size "TSP2345" (str head " expects a size or a seqable value, got " (t/show bad)))))
        (cond-> (t/class-type class-name)
          (not primitive?) (assoc :exact-array? true)
          (some? exact) (assoc :array-length exact)
          (and bounds (nil? exact)) (length/with-bounds lo hi)
          (or (some? exact) bounds) (t/with-assumption (t/assumption source)))))))

(doseq [head (keys builtins/array-constructors)]
  (defmethod special head [ctx node _]
    (let [args (args-of node)]
      (array-constructor-result ctx node head args (mapv #(eff ctx (infer ctx %)) args)))))

(defn- dimension-error [value]
  (or (numeric-coercion-error int value)
      (when (neg? (int value))
        (str "negative array dimension " (pr-str value)))))

(defn- make-array-result [ctx node [component & dimensions :as args] types]
  (let [[source & sizes] types]
    (cond
      (< (count args) 2)
      (do (report! ctx node "TSP2554" "make-array expects a class and at least one dimension")
          t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [cls (exact-class-object ctx source)
            remaining-rank (- 255 (array-rank cls))]
        (when (or (nil? cls) (t/nilable? (:env ctx) source))
          (assignable! ctx component source (t/class-type "java.lang.Class")))
        (doseq [[dim size] (map vector dimensions sizes)]
          (assignable! ctx dim size array-index-cast-type)
          (when-let [message (some dimension-error (numeric-literals (:env ctx) dim size))]
            (report! ctx dim "TSP2345" (str "make-array cannot use this dimension (" message ")"))))
        (cond
          (= Void/TYPE cls)
          (do (report! ctx component "TSP2345" "make-array cannot use void as its component")
              t/unknown)

          (> (count dimensions) remaining-rank)
          (do (report! ctx (nth dimensions remaining-rank) "TSP2345"
                       "make-array exceeds the JVM limit of 255 array dimensions")
              t/unknown)

          cls
          (let [size (first sizes)
                n (shared-length (map literal-array-size (t/members (:env ctx) size)))
                [lo hi :as bounds] (when (nil? n) (bounded-array-constructor-sizes ctx 'make-array size))
                exact (or n (when (= lo hi) lo))]
            (cond-> (exact-array-type cls (count dimensions) exact)
              (and bounds (nil? exact)) (length/with-bounds lo hi)
              (or (some? exact) bounds) (t/with-assumption (t/assumption size))))

          :else t/unknown)))))

(defmethod special 'make-array [ctx node _]
  (let [args (args-of node)]
    (make-array-result ctx node args (mapv #(eff ctx (infer ctx %)) args))))

(defn- known-object-class ^Class [ctx form member]
  (if-let [primitive (when form (compiler-primitive-operand ctx form))]
    (primitive-boxes (symbol (.getName primitive)))
    (case (:t member)
      :nil Object
      :lit (let [v (:val member)] (if (number? v) (t/literal-number-class member) (class v)))
      :class (when-let [^Class cls (t/load-class (:name member))]
               (cond
                 (.isPrimitive cls) (primitive-boxes (symbol (.getName cls)))
                 (or (:exact-array? member) (fixed-array-component? cls)) cls))
      :prim (or (some-> (:java-boxed-class member) t/load-class)
                (when-not (#{:int :double :number} (:name member))
                  (when-let [^Class cls (some-> (t/prim->class (:name member)) t/load-class)]
                    (when (Modifier/isFinal (.getModifiers cls)) cls))))
      nil)))

(defmethod special 'class [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (if (= 1 (count inputs))
      (let [form (first (args-of node))
            input (first inputs)
            members (t/read-members (:env ctx) input)
            class-types (for [member members
                              :when (not= :nil (:t member))]
                          (if-let [^Class cls (known-object-class ctx form member)]
                            (class-object-type (.getName cls))
                            (annotated-java-type "java.lang.Class" :non-null nil)))]
        (let [origin (when (= :unknown (:t input)) (t/unknown-source input))
              result (t/with-assumption
                      (apply t/union (if (some t/may-be-nil-leaf? members) t/nil-t t/never) class-types)
                      (t/assumption input))]
          (cond-> result
            (and (t/nilable? (:env ctx) result) (proofs/stable-collection-callable? ctx 'clojure.core/class))
            (vary-meta assoc ::t/nil-reason :nullable-class)
            (and (= :missing-extern (:reason origin)) (:pos origin) (:symbol origin) (t/nilable? (:env ctx) result))
            (vary-meta assoc ::t/nil-reason :missing-extern ::nil-note
                       (assoc (select-keys origin [:file :pos])
                              :message (str "no external contract for " (:symbol origin)
                                            " establishes a non-nil input to class"))))))
      result)))

(defn- boxed-java-value-type [ctx form ty]
  (apply t/union
         (for [member (t/members (:env ctx) ty)]
           (if-let [^Class cls (when-not (= :nil (:t member)) (known-object-class ctx form member))]
             (cond-> {:t :class :name (.getName cls)}
               (= :lit (:t member)) (assoc :as (t/show member)))
             member))))

(defn- reflective-primitive-store-problems [ctx type component]
  (let [env (:env ctx)
        accepted (for [[primitive ^Class boxed] primitive-boxes
                       :when (reflected-primitive-component? (name primitive) component)]
                   {:t :class :name (.getName boxed)})]
    (for [member (t/members env type)
          :let [boxed (when (= :class (:t member)) (t/load-class (:name member)))]
          :when (not (#{:any :never} (:t member)))
          :when (not (some-> boxed unboxed name (reflected-primitive-component? component)))]
      (if (and (not (some-> ^Class boxed .getModifiers Modifier/isFinal))
               (some #(not= :mismatch (:status (t/sub-result env % member))) accepted))
        (unchecked-array-store ctx (str "Array.set cannot verify the JVM value type for " component "[]"))
        ["TSP2345" (str "Array.set cannot store " (show-ref ctx member) " in " component "[]")]))))

(defn- reflected-array-store [ctx value value-type members]
  (if (seq members)
    (let [value-type (boxed-java-value-type ctx value (eff ctx value-type))]
      (report-store-problem!
       ctx value
       (mapcat (fn [member]
                 (when-let [component (array-component member)]
                   (if (.isPrimitive component)
                     (reflective-primitive-store-problems ctx value-type (.getName component))
                     (covariant-array-store-problems ctx "Array.set" value value-type member component))))
               members))
      t/nil-t)
    t/never))

(defmethod special 'set! [ctx node _]
  (let [[target value :as args] (args-of node)]
    (if (not= 2 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "set! expects a target and a value")
          t/unknown)
      (let [{^Class field-type :type :keys [final? nullness generic argument-bounds] :as field} (field-assignment-target ctx target)
            nullness (or nullness (:nullness generic))
            value-type (infer ctx value)]
        (if-let [local (plain-local ctx target)]
          (let [field (get (::type-fields ctx) (get-in ctx [:binding-ids local]))]
            (when-not (and field (env/mutable-field? field))
              (report! ctx target "TSP2345"
                       (str "Cannot assign to " (if field "final field " "immutable local ") local)
                       (local-value-details ctx local (if field "field declared here" "local declared here")))))
          (when (and (= :sym (:op target)) (empty? (:directives target))
                     (not (java-static? ctx (:val target))))
            (check-dynamic-binding! ctx node target true)))
        (when field-type
          (record! ctx target (java-field-type field))
          (cond
            final? (report! ctx target "TSP2345" "Cannot assign to a final JVM field")

            (.isPrimitive field-type)
            (assignable! ctx value value-type
                         (case (.getName field-type)
                           "boolean" (t/prim :boolean)
                           "char" (t/class-type "java.lang.Character")
                           (t/prim :number)))

            (and (= :non-null nullness) (t/nilable? (:env ctx) (eff ctx value-type)))
            (report! ctx value "TSP2531"
                     (str "Cannot assign a value that may be nil to non-null JVM field " (:name field)))

            generic
            (let [argument (:argument generic)]
              (check-java-generic-argument! ctx value value-type (t/java-argument-class argument)
                                            (when (map? argument) argument)))

            argument-bounds
            (let [problems (reference-store-problems ctx 'set! value (boxed-java-value-type ctx value (eff ctx value-type))
                                                       field-type)]
              (if (seq problems)
                (report-store-problem! ctx value problems)
                (check-java-generic-argument! ctx value value-type (:class argument-bounds) argument-bounds)))

            :else
            (report-store-problem!
             ctx value
             (reference-store-problems ctx 'set! value (boxed-java-value-type ctx value (eff ctx value-type))
                                       field-type))))
        value-type))))

(defn- inferred-array-type [ctx node ^Class component n exact?]
  (try
    (cond-> (t/class-type (.getName (.arrayType component)))
      exact? (assoc :exact-array? true)
      (some? n) (assoc :array-length n))
    (catch IllegalArgumentException _
      (report! ctx node "TSP2345" "into-array exceeds the JVM limit of 255 array dimensions")
      t/never)))

(defn- array-input-vector-forms [arg]
  (when (and (= :vector (:op arg)) (empty? (:directives arg)) (not (env/tag-node arg)))
    (:children arg)))

(defn- array-input-length [member]
  (if (and (= :lit (:t member)) (string? (:val member)))
    (.length ^String (:val member))
    (exact-sequence-length member)))

(defn- array-input-element [ctx member]
  (if-let [component (array-component member)]
    (let [name (.getName component)
          exact-class {:t :class :name name}]
      (cond
        (.isPrimitive component) exact-class
        (#{:int :double} (t/class->prim name)) (t/union exact-class t/nil-t)
        :else (array-read-type member)))
    (elem-type ctx member)))

(defn- implicit-array-component [ctx form member]
  (if-let [exact (known-object-class ctx form member)]
    [exact true]
    [(or (when (= :class (:t member)) (t/load-class (:name member))) Object) false]))

(defn- implicit-into-array-member [ctx arg member]
  (let [env (:env ctx)
        items (:items member)
        forms (array-input-vector-forms arg)
        n (array-input-length member)]
    (if (= 0 n)
      (inferred-array-type ctx arg Object 0 true)
      (let [element (when-not items (array-input-element ctx member))
            first-type (if items (first items) element)
            components (distinct (cond-> (mapv #(implicit-array-component ctx (first forms) %) (t/members env first-type))
                                   (and (nil? n) (zero? (first (length/bounds member)))) (conj [Object true])))
            tail (cond
                   items (map-indexed (fn [i item] [(get forms (inc i)) item]) (rest items))
                   (= 1 n) []
                   :else [[nil element]])]
        (doseq [[form ty] tail]
          (let [actual (boxed-java-value-type ctx form (eff ctx ty))]
            (report-store-problem!
             ctx (or form arg)
             (mapcat #(reference-store-problems ctx 'into-array (or form arg) actual %)
                     (for [[component exact?] components :when (and exact? (not= Object component))] component)))))
        (apply t/union (map (fn [[component exact?]] (inferred-array-type ctx arg component n exact?)) components))))))

(defn- into-array-primitive-problems [ctx node form ty component]
  (let [env (:env ctx)
        expected (if (= "boolean" component) (t/prim :boolean) array-index-cast-type)]
    (mapcat (fn [member]
              (if-let [boxed (known-object-class ctx form member)]
                (when-not (contains? (second (builtins/primitive-array-stores (unboxed boxed))) component)
                  [["TSP2345" (str "into-array cannot store " (show-ref ctx member) " in " component "[]")]])
                (or (seq (problems ctx node member expected))
                    (when-not (#{:any :never} (:t member))
                      [(unchecked-array-store ctx (str "into-array cannot verify the JVM value type for " component "[]"))]))))
            (t/members env ty))))

(defn- explicit-into-array-elements [ctx arg members]
  (let [forms (array-input-vector-forms arg)]
    (mapcat (fn [member]
              (when (not= 0 (array-input-length member))
                (if-let [items (:items member)]
                  (map vector (concat forms (repeat nil)) items)
                  [[nil (array-input-element ctx member)]])))
            members)))

(defn- check-reference-into-array! [ctx arg members component]
  (doseq [[form ty] (explicit-into-array-elements ctx arg members)
          :let [node (or form arg)
                actual (boxed-java-value-type ctx form (eff ctx ty))]
          :when (not= :unknown (:t actual))]
    (report-store-problem! ctx node (reference-store-problems ctx 'into-array node actual component))))

(defn- check-primitive-into-array! [ctx arg members ^Class component]
  (let [name (.getName component)
        ;; RT.seqToTypedArray uses checked Clojure casts for these five components.
        coerce (when (#{"byte" "short" "int" "char" "float"} name)
                 (first (builtins/primitive-array-stores (symbol name))))
        expected (if (= "float" name) (t/prim :number) array-index-cast-type)]
    (doseq [[form ty] (explicit-into-array-elements ctx arg members)
            :let [node (or form arg)
                  actual (eff ctx ty)]]
      (if coerce
        (do (assignable! ctx node actual expected)
            (when (t/sub? (:env ctx) actual expected)
              (when-let [message (some #(numeric-coercion-error coerce %)
                                       (numeric-literals (:env ctx) form actual))]
                (report! ctx node "TSP2345" (str "into-array cannot coerce the value (" message ")")))))
        (report-store-problem! ctx node (into-array-primitive-problems ctx node form actual name))))))

(def ^:private into-array-input
  (t/union t/nil-t
           (t/class-type "clojure.lang.Seqable") (t/class-type "java.lang.Iterable")
           (t/class-type "java.lang.CharSequence") (t/class-type "java.util.Map")))

(defn- into-array-result [ctx node [component :as args] types]
  (let [source (peek types)]
    (cond
      (not (#{1 2} (count args)))
      (do (report! ctx node "TSP2554" "into-array expects one or two arguments") t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [env (:env ctx)
            arg (peek args)
            members (t/members env source)
            explicit? (= 2 (count args))
            cls (when explicit? (exact-class-object ctx (first types)))
            expected-class (t/class-type "java.lang.Class")
            bad (some #(when (and (not (array-component %))
                                  (= :mismatch (:status (t/sub-result env % into-array-input))))
                         %)
                      members)]
        (when (and explicit?
                   (= :mismatch (:status (t/sub-result env (first types) expected-class))))
          (assignable! ctx component (first types) expected-class))
        (cond
          bad
          (do (report! ctx arg "TSP2345" (str "into-array cannot sequence " (t/show bad)))
              t/unknown)

          (not explicit?)
          (t/with-assumption (apply t/union (map #(implicit-into-array-member ctx arg %) members))
                             (t/assumption source))

          (= Void/TYPE cls)
          (do (report! ctx component "TSP2345" "into-array cannot use void as its component")
              t/never)

          cls
          (let [n (shared-length (map array-input-length members))]
            (if (.isPrimitive cls)
              (check-primitive-into-array! ctx arg members cls)
              (check-reference-into-array! ctx arg members cls))
            (cond-> (inferred-array-type ctx component cls n true)
              (some? n) (t/with-assumption (t/assumption source))))

          :else t/unknown)))))

(defmethod special 'into-array [ctx node _]
  (let [args (args-of node)]
    (into-array-result ctx node args (mapv #(eff ctx (infer ctx %)) args))))

(def ^:private to-array-input
  (t/union t/nil-t (t/prim :string)
           (t/class-type "java.lang.Iterable") (t/class-type "java.util.Map")))

(defn- converted-object-array [n]
  (cond-> (assoc (t/class-type (builtins/array-constructors 'object-array)) :exact-array? true)
    (some? n) (assoc :array-length n)))

(defn- list-expression-length [ctx arg]
  (when (and (empty? (:directives arg)) (not (env/tag-node arg)))
    (let [head (proofs/builtin-head ctx arg)
          quoted (case (:op arg)
                   :quote (first (:children arg))
                   :list (when (= 'quote head) (second (:children arg)))
                   nil)]
      (cond
        (= 'list head) (count (args-of arg))
        (= :list (:op quoted)) (count (:children quoted))))))

(defn- to-array-member [ctx member]
  (if-let [component (array-component member)]
    ;; RT.toArray returns reference arrays directly and boxes primitive arrays.
    {:type (if (.isPrimitive component)
             (converted-object-array (:array-length member))
             (dissoc member :platform))}
    (let [object-array (t/class-type (builtins/array-constructors 'object-array))]
      (if (= :any (:t member))
        {:type object-array}
        (let [result (t/sub-result (:env ctx) member to-array-input)]
          (case (:status result)
            :proved {:type (converted-object-array
                            (if (and (= :lit (:t member)) (string? (:val member)))
                              (.length ^String (:val member))
                              (exact-sequence-length member)))}
            :inconclusive {:type object-array :reasons (:reasons result)}
            ;; list? names IPersistentList, which does not require Iterable.
            :mismatch (if (= "clojure.lang.IPersistentList" (:name member))
                        {:type (converted-object-array nil) :reasons #{:unsupported}}
                        {:bad member})))))))

(defn- array-conversion-results [ctx form source]
  (if-some [n (list-expression-length ctx form)]
    [{:type (converted-object-array n)}]
    (mapv #(to-array-member ctx %) (t/members (:env ctx) source))))

(defn- report-array-conversion! [ctx node label results]
  (let [bad (some :bad results)
        unchecked (into #{} (mapcat :reasons) results)]
    (cond
      bad (report! ctx node "TSP2345"
                   (str label " expects nil, a JVM array, an Iterable, a Map or a string, got " (t/show bad)))
      (seq unchecked) (report! ctx node "TSP210-01" (str label " input type is not checked")
                               :severity (if (:strict (:opts ctx)) :error :warning)
                               :reasons unchecked))))

(defn- to-array-result [ctx node [arg :as args] types]
  (let [source (first types)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "to-array expects one argument") t/unknown)

      (= t/never source) t/never

      :else
      (let [results (array-conversion-results ctx arg source)]
        (report-array-conversion! ctx arg "to-array" results)
        (t/with-assumption (apply t/union (keep :type results)) (t/assumption source))))))

(defmethod special 'to-array [ctx node _]
  (let [args (args-of node)]
    (to-array-result ctx node args (mapv #(eff ctx (infer ctx %)) args))))

(defn- array-rows-result [env member known-list?]
  (cond
    known-list? {:status :proved}
    (= "clojure.lang.IPersistentList" (:name member)) {:status :inconclusive :reasons #{:unsupported}}
    :else (t/sub-result env member (t/class-type "java.util.Collection"))))

(defn- check-array-rows! [ctx arg member forms n]
  (when (and (not= :any (:t member)) (not= 0 n) (not= 0 (second (length/bounds member))))
    (if-let [items (:items member)]
      (doseq [[i ty] (map-indexed vector items)
              :let [form (get forms i)]]
        (report-array-conversion! ctx (or form arg) "to-array-2d row"
                                  (array-conversion-results ctx form (eff ctx ty))))
      (report-array-conversion! ctx arg "to-array-2d row"
                                (array-conversion-results ctx nil (eff ctx (elem-type ctx member)))))))

(defn- to-array-2d-result [ctx node [arg :as args] input]
  (let [direct? (nil? input)]
    (if (not= 1 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "to-array-2d expects one argument")
          t/unknown)
      (let [list? (= 'list (proofs/builtin-head ctx arg))
            forms (cond
                    list? (args-of arg)
                    (= :vector (:op arg)) (:children arg))
            source (eff ctx
                        (cond
                          (not direct?) input
                          list?
                          (let [items (mapv #(dissoc (infer ctx %) :fresh) forms)]
                            (record! ctx arg (if (some #{t/never} items) t/never
                                                (assoc (t/tuple items) :kind :seq))))
                          :else (infer ctx arg)))
            env (:env ctx)
            n (list-expression-length ctx arg)
            members (remove #(= :never (:t %)) (t/members env source))
            results (mapv #(vector % (array-rows-result env % (some? n))) members)
            rejected (keep (fn [[m r]] (when (= :mismatch (:status r)) m)) results)
            bad (first (remove #(= :nil (:t %)) rejected))
            unchecked (into #{} (comp (map second) (mapcat :reasons)) results)
            accepted (keep (fn [[m r]] (when (= :proved (:status r)) m)) results)]
        (cond
          bad
          (report! ctx arg "TSP2345" (str "to-array-2d expects a java.util.Collection, got " (t/show bad)))
          (seq rejected)
          (report! ctx arg "TSP2531" "to-array-2d collection may be nil")
          (seq unchecked)
          (report! ctx arg "TSP210-01" "to-array-2d collection type is not checked"
                   :severity (if (:strict (:opts ctx)) :error :warning) :reasons unchecked))
        (doseq [member accepted]
          (check-array-rows! ctx arg member forms n))
        (if (or (seq accepted) (seq unchecked))
          (let [row-count (or n (when-not (seq unchecked) (shared-length (map exact-sequence-length accepted))))]
            (t/with-assumption
             (cond-> (assoc (t/class-type "[[Ljava.lang.Object;") :exact-array? true)
               (some? row-count) (assoc :array-length row-count))
             (t/assumption source)))
          t/never)))))

(defmethod special 'to-array-2d [ctx node _]
  (to-array-2d-result ctx node (args-of node) nil))

(defn- indirect-array-call [ctx node head sites inputs]
  ;; Function values use the library's reflective overloads, even at arities
  ;; where direct aget/aset calls would be inlined by the compiler.
  (let [source (first inputs)
        site (first sites)]
    (cond
      (some #{t/never} inputs) t/never
      (t/primitive-array-casts head) (runtime-cast-result ctx site (t/primitive-array-casts head) (eff ctx source))
      (builtins/primitive-store-heads head) (primitive-store-result ctx node head sites inputs)
      (builtins/array-constructors head) (array-constructor-result ctx node head sites (mapv #(eff ctx %) inputs))
      :else
      (case head
        aclone (array-clone-type ctx site head source)
        alength (array-length-result ctx site head (eff ctx source))
        aget (aget-result ctx node sites inputs false)
        aset (aset-result ctx node sites inputs false)
        make-array (make-array-result ctx node sites (mapv #(eff ctx %) inputs))
        into-array (into-array-result ctx node sites (mapv #(eff ctx %) inputs))
        to-array (to-array-result ctx node sites [(eff ctx source)])
        to-array-2d (to-array-2d-result ctx node sites source)))))

(doseq [[h [offset nullable?]] {'seq [0 true] 'next [1 true] 'rest [1 false]}]
  (defmethod special h [ctx node _]
    (if-let [source (unary-sequence-source ctx node h)]
      (sequence-tail ctx source offset nullable? (= 'rest h))
      t/unknown)))
