(in-ns 'typespec.check)

(defn- array-argument-status [ty]
  (case (:t ty)
    (:any :never) :proved
    (:unknown :var :rigid :ivar) :inconclusive
    :nil :nil
    :class (if-let [^Class cls (t/load-class (:name ty))]
             (cond
               (.isArray cls) :proved
               (.isAssignableFrom cls (t/load-class "[B")) :inconclusive
               :else :mismatch)
             :inconclusive)
    :mismatch))

(defn- checked-array-members [ctx node head source]
  (let [members (t/members (:env ctx) source)
        by-status (group-by array-argument-status members)]
    (cond
      (seq (:mismatch by-status))
      (report! ctx node "TSP2345"
               (str head " expects a JVM array, got " (t/show (first (:mismatch by-status)))))

      (seq (:nil by-status))
      (report! ctx node "TSP2531" (str head " argument may be nil"))

      (seq (:inconclusive by-status))
      (report! ctx node "TSP210-01" (str head " argument is not known to be a JVM array")
               :severity (if (:strict (:opts ctx)) :error :warning) :reasons #{:unknown}))
    members))

(defn- array-clone-type [ctx array head source]
  (let [members (checked-array-members ctx array head (eff ctx source))]
    (t/with-assumption
     (apply t/union (map #(dissoc % :platform)
                         (remove #(#{:nil :mismatch} (array-argument-status %)) members)))
     (t/assumption source))))

(defmethod special 'aclone [ctx node _]
  (let [[array :as args] (args-of node)
        [source] (mapv #(infer ctx %) args)]
    (if (= 1 (count args))
      (array-clone-type ctx array 'aclone source)
      (do (report! ctx node "TSP2554" "aclone expects one JVM array")
          t/unknown))))

(defn- known-array-lengths [members]
  (when (and (seq members) (every? :array-length members))
    (into #{} (map :array-length) members)))

(defn- known-array-length-bounds [member]
  (when (array-component member)
    (let [[lo hi :as bounds] (sequence-member-bounds member)]
      (when (and (some? hi) (<= 0 lo hi Integer/MAX_VALUE))
        bounds))))

(defn- array-length-result [ctx node head source]
  (let [members (checked-array-members ctx node head source)
        exact (known-array-lengths members)
        bounds (when (and (not exact) (not (:guards-disabled? ctx))
                          (or (not= 'alength head) (proofs/stable-proof-var? (:env ctx) 'clojure.core/alength)))
                 (mapv known-array-length-bounds members))
        result (cond
                 exact (apply t/union (map #(t/lit (int %)) (sort exact)))
                 (and (seq bounds) (every? some? bounds))
                 (apply t/union
                        (for [[lo hi] bounds]
                          (if (= lo hi)
                            (t/lit (int lo))
                            (assoc (t/fixed-int-range lo (inc' hi)) :java-boxed-class "java.lang.Integer")))))]
    (or (when result (t/with-assumption result (t/assumption source)))
        (jvm-value-type "int"))))

(defmethod special 'alength [ctx node _]
  (let [[arg :as args] (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "alength expects one argument") t/unknown)

      (= t/never source) t/never

      :else
      (array-length-result ctx arg 'alength source))))

(defn- array-component ^Class [member]
  (when (= :class (:t member))
    (some-> ^Class (t/load-class (:name member)) .getComponentType)))

(defn- check-string-format-array! [ctx node inputs]
  ;; Both overloads end in String, Object[]. A null varargs array
  ;; supplies null for every position, unlike an empty array.
  (let [array (last inputs)
        template (nth inputs (- (count inputs) 2))
        size (:array-length array)]
    (when (and size (= :lit (:t template)) (string? (:val template))
               (not (or (:guards-disabled? ctx) (:platform array)
                        (t/assumption template) (t/assumption array)
                        (identical? node (::expected-format-arity ctx))))
               (when-let [component (array-component array)] (not (.isPrimitive component))))
      (when-let [[_ _ required] (format-template-info (:val template))]
        (when (< size required)
          (report! ctx node "TSP2554"
                   (str "String/format template requires at least " required
                        " value(s), got an array of length " size)))))))

(defn- array-read-type [member]
  (case (:t member)
    (:nil :never) t/never
    :any t/any
    :class (if-let [component (array-component member)]
             (let [name (.getName component)
                   elem (jvm-value-type (if (= "char" name) "java.lang.Character" name))]
               (if (.isPrimitive component) elem (t/union elem t/nil-t)))
             t/unknown)
    t/unknown))

(def ^:private array-index-cast-type
  (t/union (t/prim :number) (t/class-type "java.lang.Character")))

(defn- numeric-literals [env node ty]
  (if (and (= :char (:op node)) (= ty (t/class-type "java.lang.Character")))
    [(:val node)]
    (filter number? (map :val (t/members env ty)))))

(defn- checked-array-indices [ctx indices index-types inline?]
  (let [last-index (dec (count indices))]
    (mapv (fn [idx ty i]
            (let [char-allowed? (or inline? (< i last-index))
                  literals (numeric-literals (:env ctx) idx ty)
                  candidates (mapv (fn [v] [v (checked-int-index v)])
                                   (if char-allowed? literals (filter number? literals)))
                  bounds (jvm-index-interval ctx ty)]
              (assignable! ctx idx ty (if char-allowed? array-index-cast-type (t/prim :number)))
              {:node idx :candidates candidates :library-cast? (not inline?) :bounds bounds
               :complete? (= (count candidates) (count (t/members (:env ctx) ty)))}))
          indices index-types (range))))

(defn- array-index-out-of-bounds? [member i]
  (and (some? i) (array-component member)
       (or (neg? i) (some-> (:array-length member) (<= i)))))

(defn- checked-array-bounds [ctx members {:keys [node candidates library-cast? complete? bounds]}]
  ;; The fixed arity inlines int at the call site, where unchecked math
  ;; can change overflow behavior. The library's own casts are checked.
  (let [overflow (when library-cast? (first (filter (comp nil? second) candidates)))
        outside-bounds? (fn [member i]
                          (or (array-index-out-of-bounds? member i)
                              (and (some? i) (not (:guards-disabled? ctx))
                                   (some-> (known-array-length-bounds member) second (<= i)))))
        always-fails? (and complete? (seq candidates)
                           (every? (fn [[_ i]]
                                     (if (nil? i)
                                       library-cast?
                                       (every? #(outside-bounds? % i) members)))
                                   candidates))
        outside (first (for [[value i] candidates, member members
                             :when ((if always-fails? outside-bounds? array-index-out-of-bounds?) member i)]
                         [value i member]))
        range-fails? (when-let [[lo hi] bounds]
                       (and (seq members)
                            (every? (fn [member]
                                      (and (array-component member)
                                           (or (neg? hi)
                                               (when-let [[_ upper] (known-array-length-bounds member)]
                                                 (or (zero? upper) (<= upper lo))))))
                                    members)))]
    (cond
      overflow
      (report! ctx node "TSP330-02" (str "array index " (pr-str (first overflow)) " cannot be represented as a JVM int"))

      range-fails?
      (let [[lo hi] bounds]
        (report! ctx node "TSP330-02" (str "array index range [" lo ", " hi "] is out of bounds")))

      outside
      (let [[value i member] outside]
        (report! ctx node "TSP330-02"
                 (str "array index " (pr-str value)
                      (when (not= value i) (str " (converted to " i ")"))
                      (if always-fails? " is" " may be") " out of bounds"
                      (if-let [n (:array-length member)]
                        (str " for length " n)
                        (when-not (array-index-out-of-bounds? member i)
                          (str " for maximum length " (second (known-array-length-bounds member)))))))))
    (if (or always-fails? range-fails?) [] members)))

(defn- reflected-primitive-component? [from to]
  (contains? (second (builtins/primitive-array-stores (symbol from))) to))

(defn- checked-reflected-primitive-components [ctx array head setter? primitive members]
  (let [compatible? (fn [member]
                      (if-let [component (some-> (array-component member) .getName)]
                        (if setter?
                          (reflected-primitive-component? primitive component)
                          (reflected-primitive-component? component primitive))
                        true))
        {compatible true incompatible false} (group-by compatible? members)]
    (when-let [member (first incompatible)]
      (report! ctx array "TSP2345" (str head " cannot use array component " (.getTypeName (array-component member)))))
    compatible))

(defn- reflected-array-access [ctx {:keys [name ret params]} [array index value] [source index-type value-type]]
  (let [source (eff ctx source)
        head (str "Array." name)]
    (if (= "getLength" name)
      (array-length-result ctx array head source)
      (let [members (remove #(#{:nil :mismatch} (array-argument-status %))
                            (checked-array-members ctx array head source))
            [bounds] (checked-array-indices ctx [index] [(eff ctx index-type)] true)
            members (checked-array-bounds ctx members bounds)
            result (case name
                     "get"
                     (apply t/union
                            (for [member members :let [^Class component (array-component member)]]
                              (cond
                                (and component (.isPrimitive component))
                                (let [^Class boxed (get primitive-boxes (symbol (.getName component)))]
                                  (if (= Boolean boxed) (t/prim :boolean) {:t :class :name (.getName boxed)}))

                                (= Object component) (t/union t/some-t t/nil-t)
                                :else (array-read-type member))))

                     "set" (reflected-array-store ctx value value-type members)

                     (let [setter? (= "void" ret)
                           primitive (if setter? (peek params) ret)]
                       (if (seq (checked-reflected-primitive-components ctx array head setter? primitive members))
                         (jvm-value-type (if (= ret "char") "java.lang.Character" ret))
                         t/never)))]
        (t/with-assumption result (or (t/assumption source) (t/assumption index-type) (t/assumption value-type)))))))

(defn- aget-result [ctx node [array & indices :as args] inputs direct?]
  (let [[source & index-types :as types] (mapv #(eff ctx %) inputs)
        known-array? (and direct? (= 2 (count args)) (not (:guards-disabled? ctx))
                          (when-let [local (plain-local ctx array)]
                            (contains? (::read-only-reflection-arrays ctx) (get-in ctx [:binding-ids local]))))]
    (cond
      (< (count types) 2)
      (do (report! ctx node "TSP2554" "aget expects an array and at least one index") t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [env (:env ctx)
            source (if known-array? (t/remove-nil env source) source)
            indices (checked-array-indices ctx indices index-types (and direct? (= 2 (count args))))]
        (t/with-assumption
         (loop [current source, receiver array, [idx & more] indices]
           (let [members (checked-array-members ctx receiver 'aget current)
                 element (apply t/union (map array-read-type (checked-array-bounds ctx members idx)))]
             (if (and (seq more) (not (#{:unknown :any :never} (:t element))))
               (recur element (:node idx) more)
               (if known-array? (t/remove-nil env element) element))))
         (or (t/assumption source) (some t/assumption index-types)))))))

(defmethod special 'aget [ctx node _]
  (let [args (args-of node)]
    (aget-result ctx node args (mapv #(infer ctx %) args) true)))

(defn- fixed-array-component? [^Class component]
  (if (.isArray component)
    (recur (.getComponentType component))
    (Modifier/isFinal (.getModifiers component))))

(defn- unchecked-array-store [ctx message]
  ["TSP210-01" message {:severity (if (:strict (:opts ctx)) :error :warning)
                         :reasons #{:unsupported}}])

(defn- boxed-class-problems [ctx head value ty {:keys [name] :as boxed-type} nullable?]
  (let [env (:env ctx)
        component-type (t/class-type name)
        expected (if nullable? (t/union boxed-type t/nil-t) boxed-type)
        unchecked [(unchecked-array-store ctx (str head " cannot verify the boxed value class for " name))]]
    (mapcat (fn [actual]
              (let [literal (:val actual)
                    boxed (known-number-box actual)]
                (cond
                  boxed
                  (problems ctx value
                            {:t :class :name (.getName ^Class boxed) :as (t/show actual)}
                            expected)

                  (and (:ambiguous-number-box? actual) (t/sub? env (t/lit-prim literal) component-type))
                  unchecked

                  ;; Numeric predicates do not identify the boxed JVM class.
                  (and (= :prim (:t actual)) (t/sub? env component-type actual))
                  unchecked

                  :else (problems ctx value actual expected))))
            (t/members env ty))))

(def ^:private unboxed
  (into {} (map (fn [[name boxed]] [boxed name])) primitive-boxes))

(defn- reflected-aset-match? [component boxed]
  ;; Clojure 1.12's Reflector retries with widened boxed arguments.
  (let [widened (case (unboxed boxed)
                  (byte short int) Long
                  float Double
                  boxed)]
    (or (Reflector/paramArgTypeMatch component boxed)
        (Reflector/paramArgTypeMatch component widened))))

(defn- inline-aset-status [^Class component boxed compiler-class static-array? literal]
  (let [candidate (or compiler-class (some-> (unboxed boxed) str t/load-class))
        compiled? (and candidate (Reflector/paramArgTypeMatch component candidate))
        reflected? (reflected-aset-match? component boxed)
        overflow? (and compiled? (= Integer/TYPE component) (= Long boxed) (number? literal)
                       (not (<= Integer/MIN_VALUE literal Integer/MAX_VALUE)))]
    (cond
      overflow? :overflow-risk
      (or reflected? (and compiled? static-array? compiler-class)) :proved
      compiled? :inconclusive
      :else :mismatch)))

(defn- compiler-primitive-operand ^Class [ctx value]
  (let [head (proofs/builtin-head ctx value)
        args (args-of value)]
    (cond
      (and (= 1 (count args)) (primitive-boxes head))
      (t/load-class (str head))

      (and (= 'aget head) (= 2 (count args)))
      (when-let [^Class component (some-> ^Class (some-> (compiler-value-class ctx (first args)) t/load-class)
                                          .getComponentType)]
        (when (.isPrimitive component) component))

      (and (= :sym (:op value)) (empty? (:directives value)))
      (let [class-name (if-let [sym (plain-local ctx value)]
                         (get-in ctx [:compiler-local-classes sym])
                         (when-not (env/tag-node value)
                           (compiler-static-field-class ctx (:val value))))]
        (when (t/primitives class-name) (t/load-class class-name))))))

(defn- primitive-aset-problems [ctx value ty ^Class component inline? static-array?]
  (let [env (:env ctx)
        name (.getName component)
        primitive (compiler-primitive-operand ctx value)
        primitive-box (when primitive (primitive-boxes (symbol (.getName primitive))))
        expected (case name
                   "boolean" (t/prim :boolean)
                   "char" (t/class-type "java.lang.Character")
                   (if (and (not inline?) (contains? (second (builtins/primitive-array-stores 'char)) name))
                     array-index-cast-type
                     (t/prim :number)))]
    (mapcat (fn [member]
              (let [literal (:val member)
                    boxed (or primitive-box
                              (some-> (:java-boxed-class member) t/load-class)
                              (when (= :lit (:t member))
                                (if (number? literal) (t/literal-number-class member) (class literal)))
                              (when (= :class (:t member)) (t/load-class (:name member)))
                              (when (= :boolean (:name member)) Boolean))
                    compiler-class (cond
                                     primitive primitive
                                     (and (= :num (:op value)) (#{Long Double} boxed))
                                     (t/load-class (str (unboxed boxed)))
                                     (#{:num :bool :char} (:op value)) boxed)
                    status (cond
                             (#{:any :never} (:t member)) :proved
                             (= :nil (:t member)) :mismatch
                             (nil? boxed) (if (= :mismatch (:status (t/sub-result env member expected)))
                                            :mismatch :inconclusive)
                             inline? (inline-aset-status component boxed compiler-class static-array? literal)
                             (contains? (second (builtins/primitive-array-stores (unboxed boxed))) name) :proved
                             :else :mismatch)]
                (case status
                  :proved nil
                  :mismatch [["TSP2345" (str "aset cannot store " (if primitive-box (.getSimpleName ^Class primitive-box)
                                                                   (show-ref ctx member))
                                             " in " name "[]")]]
                  :overflow-risk [(unchecked-array-store ctx "aset int conversion may overflow with checked math")]
                  :inconclusive [(unchecked-array-store ctx (str "aset cannot verify the JVM value type for " name "[]"))])))
            (t/members env ty))))

(defn- reference-store-problems [ctx head value ty ^Class component]
  (let [name (.getName component)
        component-type (t/class-type name)]
    (if (#{:int :double} (:name component-type))
      (boxed-class-problems ctx head value ty {:t :class :name name} true)
      (problems ctx value ty (t/union component-type t/nil-t)))))

(defn- covariant-array-store-problems [ctx head value ty member ^Class component]
  (or (seq (reference-store-problems ctx head value ty component))
      (when (and (not (:exact-array? member))
                 (not (fixed-array-component? component))
                 (not (#{:nil :any} (:t (t/resolve-t (:env ctx) ty)))))
        [(unchecked-array-store ctx (str head " runtime array component may be narrower than " (.getName component)))])))

(defn- array-store-problems [ctx value ty member inline? compiler-array]
  (when-let [component (array-component member)]
    (if (.isPrimitive component)
      (primitive-aset-problems ctx value ty component inline? (= compiler-array (:name member)))
      (covariant-array-store-problems ctx 'aset value ty member component))))

(defn- array-store-target [ctx head array source indices]
  (loop [current source, receiver array, [idx & more] indices]
    (let [members (checked-array-bounds ctx (checked-array-members ctx receiver head current) idx)]
      (if (and (seq more) (seq members))
        (recur (apply t/union (map array-read-type members)) (:node idx) more)
        [receiver members]))))

(defn- aset-inline-result [receivers value-type]
  (if (some #(some-> (array-component %) .isPrimitive) receivers)
    (apply t/union
           (for [member receivers :when (not (#{:nil :never} (:t member)))]
             (if-let [component (array-component member)]
               (if (.isPrimitive component) (array-read-type member) value-type)
               t/unknown)))
    value-type))

(defn- report-store-problem! [ctx value issues]
  (when-let [[code message extra] (or (first (remove #(= "TSP210-01" (first %)) issues)) (first issues))]
    (apply report! ctx value code message (mapcat identity extra))))

(defn- check-array-store-value! [ctx value value-type receivers inline? compiler-array]
  (let [ty (eff ctx value-type)]
    (report-store-problem! ctx value (mapcat #(array-store-problems ctx value ty % inline? compiler-array) receivers))))

(defn- aset-result [ctx node args types direct?]
  (let [source (eff ctx (first types))]
    (cond
      (< (count args) 3)
      (do (report! ctx node "TSP2554" "aset expects an array, at least one index and a value") t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [indices (subvec args 1 (dec (count args)))
            index-types (mapv #(eff ctx %) (subvec types 1 (dec (count types))))
            inline? (and direct? (= 1 (count indices)))
            value (peek args)
            value-type (peek types)
            compiler-array (when inline? (compiler-value-class ctx (first args)))
            indices (checked-array-indices ctx indices index-types inline?)
            [_ receivers] (array-store-target ctx 'aset (first args) source indices)]
        (if (seq receivers)
          (do (check-array-store-value! ctx value value-type receivers inline? compiler-array)
              (t/with-assumption (if inline? (aset-inline-result receivers value-type) value-type)
                                 (or (t/assumption value-type) (t/assumption source))))
          t/never)))))

(defmethod special 'aset [ctx node _]
  (let [args (args-of node)]
    (aset-result ctx node args (mapv #(infer ctx %) args) true)))

(defn- array-loop-binding-problem [index target]
  (if-let [malformed (some #(when-not (and (= :sym (:op %)) (simple-symbol? (:val %))) %)
                           [index target])]
    [malformed "expects a local symbol for this binding"]
    (when (= (:val index) (:val target))
      [index "requires distinct index and result bindings"])))

(defmethod special 'amap [ctx node _]
  (let [[array index target body :as args] (args-of node)
        source (when array (infer ctx array))
        [bad-binding message] (array-loop-binding-problem index target)]
    (cond
      (not= 4 (count args))
      (do (report! ctx node "TSP2554" "amap expects an array, an index name, a result name and an expression")
          t/unknown)

      bad-binding
      (do (report! ctx bad-binding "TSP2345" (str "amap " message))
          t/unknown)

      (= t/never source) t/never

      :else
      (let [clone-type (array-clone-type ctx array 'amap source)]
        (when-not (or (= t/never clone-type)
                      (= #{0} (known-array-lengths (t/members (:env ctx) clone-type))))
          (let [target-sym (:val target)
                index-sym (:val index)
                compiler-array (when-not (env/tag-node target)
                                 (clone-compiler-class (compiler-value-class ctx array)))
                target-ctx (cond-> (bind-pattern ctx target clone-type)
                             compiler-array (assoc-in [:compiler-local-classes target-sym] compiler-array)
                             compiler-array (update :hinted conj target-sym))
                body-ctx (-> (bind-pattern target-ctx index (t/prim :int))
                             (assoc-in [:compiler-local-classes index-sym] "long")
                             (dissoc :recur-target))
                target-type (record! target-ctx target (get-in target-ctx [:locals target-sym]))
                _ (record! body-ctx index (get-in body-ctx [:locals index-sym]))
                body-type (infer body-ctx body)]
            (check-array-store-value! body-ctx body body-type (t/members (:env ctx) (eff ctx target-type))
                                      true (get-in target-ctx [:compiler-local-classes target-sym]))))
        clone-type))))

(defn- numeric-coercion-error [coerce value]
  (try
    (coerce value)
    nil
    (catch IllegalArgumentException e (ex-message e))
    (catch ArithmeticException e (ex-message e))))

(defn- check-primitive-store-value! [ctx head value actual coerce]
  (when-not (= 'aset-boolean head)
    (let [expected (if (#{'aset-float 'aset-double} head) (t/prim :number) array-index-cast-type)]
      (assignable! ctx value actual expected)
      (when (t/sub? (:env ctx) actual expected)
        (when-let [message (some #(numeric-coercion-error coerce %)
                                 (numeric-literals (:env ctx) value actual))]
          (report! ctx value "TSP2345" (str head " cannot coerce the value (" message ")")))))))

;; Array.setX accepts the JVM widening conversions from X to the component.
(defn- primitive-store-result [ctx node head [array :as args] types]
  (let [[coerce components] (builtins/primitive-store-heads head)
        source (first types)]
    (cond
      (< (count args) 3)
      (do (report! ctx node "TSP2554" (str head " expects an array, at least one index and a value"))
          t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [indices (subvec args 1 (dec (count args)))
            index-types (mapv #(eff ctx %) (subvec types 1 (dec (count types))))
            value-type (peek types)
            indices (checked-array-indices ctx indices index-types false)
            [target receivers] (array-store-target ctx head array (eff ctx source) indices)]
        (if (seq receivers)
          (do (when-let [bad (some #(when-let [component (array-component %)]
                                    (when-not (components (.getName component)) %))
                                 receivers)]
                (report! ctx target "TSP2345" (str head " cannot write to " (t/show bad))))
              (check-primitive-store-value! ctx head (peek args) (eff ctx value-type) coerce)
              (t/with-assumption value-type (or (t/assumption value-type) (t/assumption source))))
          t/never)))))

(doseq [head (keys builtins/primitive-store-heads)]
  (defmethod special head [ctx node _]
    (let [args (args-of node)]
      (primitive-store-result ctx node head args (mapv #(infer ctx %) args)))))
