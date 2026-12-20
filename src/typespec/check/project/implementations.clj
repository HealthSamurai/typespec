(in-ns 'typespec.check)

(defn- method-groups [forms target-ops]
  (reduce (fn [groups form]
            (cond
              (target-ops (:op form)) (conj groups [form []])
              (and (= :list (:op form)) (seq groups)) (update-in groups [(dec (count groups)) 1] conj form)
              :else groups))
          [] forms))

(defn- protocol-diagnostic! [ctx at code message & [extra]]
  (apply report! ctx at code message :severity (if (:strict (:opts ctx)) :error :warning) (mapcat identity extra)))

(defn- unchecked-protocol! [ctx node reason message]
  (coverage/uncovered! ctx node reason)
  (when (#{:warning :error} (get-in ctx [:opts :levels 'TSP430-03]))
    (protocol-diagnostic! ctx node "TSP430-03" message {:reasons #{reason}})))

(defn- implementation-parts [form]
  (env/defn-parts (update form :children #(into [{:op :sym :val 'defn}] %))))

(defn- incompatible-java-primitive-result [ctx node expected]
  (when (and (t/primitives expected) (empty? (:directives node)) (not (env/tag-node node)))
    (let [literal (:val node)
          actual (cond
                   (and (= :num (:op node)) (instance? Long literal)) "long"
                   (and (= :num (:op node)) (instance? Double literal)) "double"
                   :else (some-> (compiler-primitive-operand ctx node) .getName))]
      ;; Clojure's method compiler permits conversion within these two pairs.
      (when (and actual (not= expected actual)
                 (not (contains? #{#{"int" "long"} #{"double" "float"}} (hash-set expected actual))))
        actual))))

(defn- check-protocol-body [ctx method fixed body params expected receiver & [extension-class]]
  (let [types (or (:params expected) (mapv #(env/pattern-type (:env ctx) (:file ctx) %) fixed))
        types (if receiver (assoc types 0 receiver) types)
        compiler-classes (concat (:compiler-params expected) (repeat nil))
        method-ctx (reduce (fn [c [p ty class-name extension-class]]
                             (record! c p ty)
                             (cond
                               ;; Native extension macros replace the receiver's tag with the target class.
                               (and extension-class (= :sym (:op p)))
                               (do (binding-syntax! c p false)
                                   (-> c
                                       (bind (:val p) ty :compiler-class extension-class
                                             :hinted (not (t/primitives extension-class)) :declaration p)
                                       (update ::compiler-receiver-hints (fnil conj #{}) (:val p))))
                               (and (= ::generated-class class-name) (= :sym (:op p)))
                               (bind c (:val p) ty :hinted true :declaration p)
                               (and class-name (= :sym (:op p)) (not= "java.lang.Object" class-name))
                               (bind c (:val p) ty :compiler-class class-name
                                     :hinted (not (t/primitives class-name)) :declaration p)
                               :else (bind-pattern c p
                                                   (cond
                                                     (nil? expected) (untyped-parameter c p ty)
                                                     (and (identical? ty t/unknown)
                                                          (= "java.lang.Object" class-name) (= :sym (:op p)))
                                                     (unknown-at c p ty :java-object-parameter (:val p))
                                                     :else ty))))
                           (dissoc ctx :recur-target :load-time? ::return-origins)
                           (map vector fixed types compiler-classes (cons extension-class (repeat nil))))
        actual (infer-body method-ctx body)
        result-node (or (last body) params method)]
    (when expected
      (if-let [primitive (incompatible-java-primitive-result method-ctx result-node (:java-return expected))]
        (report! method-ctx result-node "TSP2322"
                 (str "primitive result " primitive " cannot implement return type " (:java-return expected)
                      " (" (:implementation expected) ")"))
        (check-return! (assoc method-ctx ::return-origins (::return-origins ctx))
                       result-node actual (:ret expected) (:implementation expected))))))

(defn- associated-method-arity [ctx entry arity form-kind]
  (when (and (:associated-method? entry) (#{:record :deftype} form-kind))
    (let [env (:env ctx)
          type (:type entry)
          class (:enclosing-source-class ctx)
          receiver (when class (t/class-type class))
          {:keys [id bound]} (first (:binders type))]
      (when (and receiver (= :proved (:status (t/contract-sub-result env receiver bound))))
        (when-let [clause (t/dispatch-arity (get-in type [:body :arities]) arity)]
          (t/resolve-dependent-types env (-> clause
                                             (update :params #(mapv (fn [type] (solver/substitute type {id receiver})) %))
                                             (update :ret solver/substitute {id receiver}))))))))

(declare ^:private check-object-override!)

(defn- check-protocol-group [ctx protocol methods receiver form-kind & [extension-class]]
  (let [full (qualified-var (:file ctx) (:val protocol))
        declared (get-in ctx [:env :protocols full])]
    (when declared
      (let [covered (volatile! #{})]
        (doseq [form methods
                :let [{method :name arities :arities} (implementation-parts form)
                      method-name (env/implementation-method-name method)
                      {:keys [var] allowed :arities :as declaration} (get declared method-name)
                      origin (contract-origin declaration "protocol method declaration")]]
          (if-not (and var (seq arities))
            (when-not (and (#{:reify :record :deftype} form-kind)
                           ;; defrecord generates these Object implementations itself.
                           (not (and (= :record form-kind) (#{'equals 'hashCode} method-name)))
                           (check-object-override! ctx method arities
                                                   (or receiver
                                                       (when (#{:record :deftype} form-kind)
                                                         (some-> (:enclosing-source-class ctx) t/class-type)))))
              (report! ctx (or method form) "TSP430-01"
                       (str "invalid method " (parse/unparse method) " for protocol " full)))
            (do
              (record-var-use! ctx var method :implementation)
              (doseq [{:keys [params body]} arities
                      :let [{:keys [fixed rest]} (env/split-params params)
                            n (count fixed)
                            method-arity [method-name n]
                            entry (get-in ctx [:env :vars var])
                            contracts (:contract-arities entry)
                            contract (or (associated-method-arity ctx entry n form-kind)
                                         (merge-implementation-contracts n (filter #(= n (count (:params %))) contracts)))]]
                (cond
                  (or rest (not (contains? allowed n)))
                  (report! ctx params "TSP430-01" (str var " has no fixed arity " n " in " full) :related origin)

                  (contains? @covered method-arity)
                  (report! ctx params "TSP430-01" (str "duplicate implementation of " var " with arity " n) :related origin)

                  :else
                  (do (vswap! covered conj method-arity)
                      (when-not contract
                        (let [associated? (:associated-method? entry)]
                          (coverage/uncovered! ctx method (if associated? :missing-associated-contract :missing-protocol-contract))
                          (protocol-diagnostic! ctx method "TSP430-03"
                                                (str var (if associated? " has no associated contract for this receiver at arity "
                                                             " has no s/fdef for arity ") n)
                                                {:related origin})))
                      (check-protocol-body
                       (assoc ctx ::return-origins (contract-origin (get-in ctx [:env :vars var :contract]) "method contract"))
                       method fixed body params contract receiver extension-class)))))))
        (when-not (#{:extend-protocol :extend} form-kind)
          (doseq [[method {:keys [var arities] :as declaration}] (sort-by key declared)
                  n arities :when (not (contains? @covered [method n]))]
            (coverage/uncovered! ctx protocol :missing-protocol-method)
            (protocol-diagnostic! ctx protocol "TSP430-02" (str "missing implementation of " var " with arity " n)
                                  {:related (contract-origin declaration "protocol method declaration")})))))))

(defmethod special 'proxy [ctx node _]
  (let [[_ arguments] (args-of node)
        [parent & interfaces] (proxy-parents ctx node)
        ^Class class (some-> parent t/load-class)
        final-parent? (and class (Modifier/isFinal (.getModifiers class)))
        constructors (when (and class (not final-parent?))
                       (java/constructors (if (.isInterface class) Object class) true))
        arg-nodes (when (= :vector (:op arguments)) (:children arguments))
        inputs (infer-java-arguments ctx arg-nodes constructors)]
    (cond
      final-parent?
      (do (report! ctx node "TSP2345" (str "proxy cannot extend final class " parent))
          t/never)
      (some #{t/never} inputs) t/never
      :else
      (do
        (when (some? constructors)
          (let [label (str "the " (java/short-name parent) " proxy constructor")]
            (if (seq constructors)
              (checked-java-overloads (assoc ctx :java-direct? true) node label arg-nodes inputs constructors)
              (report! ctx node "TSP2339" (str label " has no available superclass constructor")))))
        (if parent
          {:t :class :name parent :interfaces (into ["clojure.lang.IProxy"] interfaces)}
          t/unknown)))))

(defn- java-implementation-input [class-name]
  (let [type (t/class-type (if (= "char" class-name) "java.lang.Character" class-name))]
    (cond
      (= t/any type) t/unknown
      (contains? #{"byte" "short" "int" "long"} class-name) t/fixed-integer-type
      (t/primitives class-name) type
      :else (t/platform type (java/short-name class-name)))))

(defn- java-implementation-return [class-name]
  (case class-name
    "void" t/unknown
    "boolean" (t/prim :boolean)
    "char" (t/class-type "java.lang.Character")
    (if (t/primitives class-name)
      (t/prim :number)
      (t/union (t/class-type class-name) t/nil-t))))

(defn- java-implementation-overload [file method fixed overloads]
  (let [args (rest fixed)
        candidates (filter #(= (count args) (count (:params %))) overloads)
        tags (mapv env/tag-node (cons method args))]
    (if (some some? tags)
      (let [[result & parameters] (mapv #(if % (env/hint-class file %) "java.lang.Object") tags)]
        (some #(when (and (= result (:ret %)) (= parameters (:params %))) %) candidates))
      (when (= 1 (count candidates)) (first candidates)))))

(defn- java-implementation-class [ctx interface]
  (when-let [class-name (class-symbol-name ctx interface)]
    (when (or (= "java.lang.Object" class-name)
              (get-in ctx [:env :source-class-imports :java-interfaces class-name])
              (some-> ^Class (t/load-class class-name) .isInterface))
      class-name)))

(defn- declared-protocol-methods [methods]
  (into #{}
        (for [form methods
              :let [{method :name arities :arities} (implementation-parts form)
                    name (env/implementation-method-name method)]
              :when name
              {:keys [params]} arities
              :let [{:keys [fixed rest]} (env/split-params params)]
              :when (nil? rest)]
          [name (count fixed)])))

(defn- reify-result-type [ctx node]
  (let [declared (get-in ctx [:env :protocols])
        implementations (mapv (fn [[target methods]]
                                (let [name (qualified-var (:file ctx) (:val target))]
                                  {:protocol (when (contains? declared name) name)
                                   :methods (declared-protocol-methods methods)
                                   :class (java-implementation-class ctx target)}))
                              (method-groups (args-of node) #{:sym}))
        interfaces (distinct (remove #{"java.lang.Object" "clojure.lang.IObj"} (keep :class implementations)))
        protocol-methods (reduce (fn [result {:keys [protocol methods]}]
                                  (cond-> result protocol (update protocol (fnil into #{}) methods)))
                                {} implementations)]
    (when (and (seq implementations) (every? #(or (:class %) (:protocol %)) implementations))
      (let [[primary & additional] interfaces
            type (if primary
                   (assoc (t/class-type primary) :interfaces (into ["clojure.lang.IObj"] additional))
                   (t/class-type "clojure.lang.IObj"))]
        (cond-> type
          (empty? protocol-methods) (vary-meta assoc ::t/reified true)
          (seq protocol-methods)
          (assoc :protocols (set (keys protocol-methods)) :protocol-methods protocol-methods))))))

(defn- check-java-method-body [ctx class-name method fixed {:keys [params body]} receiver overload callback]
  (let [{:keys [ret] parameter-classes :params} overload
        callback (when (and (= class-name (:name receiver)) (= (:name callback) (name (:val method)))
                            (= (:params callback) parameter-classes))
                   callback)
        output (:generic-output callback)
        expected-return (if output
                          (let [base (cond-> (t/class-type (:class output))
                                       (:argument output) (assoc :java-type-args (get-in output [:argument :args])))]
                            (if (= :non-null (:nullness output)) base (t/union base t/nil-t)))
                          (java-implementation-return ret))
        ;; The compiler knows the generated receiver class even without a source-level name.
        receiver-class (if (anonymous-java-parents? (:env ctx) receiver)
                         ::generated-class
                         (:name receiver))
        expected {:params (into [t/unknown] (map (fn [i class-name]
                                                  (or (get (:generic-input-types callback) i)
                                                      (java-implementation-input class-name)))
                                                (range) parameter-classes))
                  :compiler-params (into [receiver-class] parameter-classes)
                  :ret expected-return
                  :java-return ret
                  :implementation (str (java/short-name class-name) "." (:val method))}]
    (check-protocol-body ctx method fixed body params expected receiver)
    (when callback (vreset! (:checked? callback) true))))

(def ^:private object-override-signatures
  (delay (into {}
               (keep (fn [^Method method]
                       (let [modifiers (.getModifiers method)]
                         (when (and (or (Modifier/isPublic modifiers) (Modifier/isProtected modifiers))
                                    (not (or (Modifier/isFinal modifiers) (Modifier/isStatic modifiers))))
                           [(symbol (.getName method))
                            {:params (mapv #(.getName ^Class %) (.getParameterTypes method))
                             :ret (.getName (.getReturnType method))}]))))
               (.getDeclaredMethods Object))))

(defn- check-object-override! [ctx method arities receiver]
  (when (= 1 (count arities))
    (when-let [overload (get @object-override-signatures (env/implementation-method-name method))]
      (let [arity (first arities)
            {:keys [fixed rest]} (env/split-params (:params arity))]
        (when (and (seq fixed) (nil? rest)
                   (java-implementation-overload (:file ctx) method fixed [overload]))
          (check-java-method-body ctx "java.lang.Object" method fixed arity receiver overload nil)
          true)))))

(defn- check-java-method-group [ctx interface methods receiver callback]
  (when-let [class-name (java-implementation-class ctx interface)]
    (doseq [form methods
            :let [{method :name arities :arities} (implementation-parts form)]
            :when (= :sym (:op method))
            :let [overloads (java-instance-methods (:env ctx) class-name (name (:val method)))]
            arity arities
            :let [{:keys [fixed rest]} (env/split-params (:params arity))]
            :when (and (seq fixed) (nil? rest))
            :let [overload (java-implementation-overload (:file ctx) method fixed overloads)]
            :when overload]
      (check-java-method-body ctx class-name method fixed arity receiver overload callback))))

(defn- check-instance-methods [ctx declarations receiver form-kind & [callback]]
  (doseq [[interface methods] (method-groups declarations #{:sym})]
    (cond
      (get-in ctx [:env :protocols (qualified-var (:file ctx) (:val interface))])
      (check-protocol-group ctx interface methods receiver form-kind)
      (java-implementation-class ctx interface)
      (check-java-method-group ctx interface methods receiver callback)
      :else (unchecked-protocol! ctx interface :unresolved-protocol-target
                                 (str "implementation target " (:val interface) " could not be resolved")))))

(defmethod special 'reify [ctx node _]
  (let [[target {:keys [argument callback]}] (::java-reify-context ctx)
        ctx (dissoc ctx ::java-reify-context)
        receiver (reify-result-type ctx node)
        class-name (:name receiver)
        contextual? (and receiver (identical? node target) (= class-name (:class argument)))
        checked? (when contextual? (volatile! false))]
    (check-instance-methods ctx (args-of node) receiver :reify (when checked? (assoc callback :checked? checked?)))
    (if (and checked? @checked? (every? some? (get-in callback [:receiver :args])))
      (assoc receiver :java-generic-receiver (:receiver callback))
      (or receiver t/unknown))))

(defn- directly-implements-protocol? [env protocol member]
  (or (and (= :direct-protocol (:t member)) (= protocol (:name member)))
      (and (= :associated-source (:t member)) (= protocol (:protocol member)))
      (contains? (:protocols member) protocol)
      (when-let [class (source-member-class env member)]
        (contains? (get-in env [:source-class-imports :protocol-references class]) protocol))))

(defn- stable-protocol-name [ctx node]
  (when (and (= :sym (:op node)) (empty? (:directives node))
             (not (env/tag-node node)) (not (contains? (:locals ctx) (:val node))))
    (let [name (qualified-var (:file ctx) (:val node))
          env (:env ctx)]
      (when (and (contains? (:protocols env) name)
                 (not (get-in env [:var-declarations name :root-may-change?])))
        name))))

(defn- check-protocol-call! [ctx at protocol method arity receiver]
  (when (and receiver (not (:quiet ctx)))
    (let [env (:env ctx)
          members (t/read-members (assoc env :strict-nil true) receiver)
          member-method [(symbol (name method)) arity]
          direct-status (fn [member]
                          (if-let [methods (get-in member [:protocol-methods protocol])]
                            (if (contains? methods member-method) :implemented :missing)
                            (when (or (directly-implements-protocol? env protocol member)
                                      (contains? (:metadata-protocol-methods member) (into [protocol] member-method)))
                              :implemented)))
          statuses (mapv direct-status members)]
      (cond
        (and (seq statuses) (every? #{:missing} statuses))
        (let [declaration (get-in env [:protocols protocol (first member-method)])]
          (coverage/uncovered! ctx at :missing-protocol-method)
          (protocol-diagnostic! ctx at "TSP430-02" (str "the receiver has no implementation of " method " with arity " arity)
                                {:related (contract-origin declaration "protocol method declaration")}))
        (not-every? #{:implemented} statuses)
        (unchecked-protocol! ctx at :protocol-dispatch
                             (str "dispatch to " method " with arity " arity " could not be proved for this receiver"))
        :else true))))

(defmethod special 'satisfies? [ctx node _]
  (let [[protocol _ :as args] (args-of node)
        [_ receiver :as types] (mapv #(infer ctx %) args)
        env (:env ctx)
        name (stable-protocol-name ctx protocol)]
    (cond
      (not= 2 (count types)) (do (report! ctx node "TSP2554" "satisfies? expects 2 arguments") t/unknown)
      (some #{t/never} types) t/never
      (and name
           (every? #(directly-implements-protocol? env name %) (t/read-members (assoc env :strict-nil true) receiver)))
      (t/with-assumption (t/lit true) (t/assumption receiver))
      :else (t/prim :boolean))))

(defn- bind-type-fields [ctx fields]
  (reduce (fn [c field]
            (let [class-name (env/hint-class (:file c) (env/tag-node field))
                  primitive? (t/primitives class-name)
                  bound (bind c (:val field)
                              (if primitive?
                                (java-implementation-input class-name)
                                (unknown-at c field t/unknown :unknown-instance-field (:val field)))
                              :compiler-class class-name
                              :hinted (and class-name (not primitive?)) :declaration field)]
              ;; A local shadowing a mutable field has its own binding identity.
              (assoc-in bound [::type-fields (get-in bound [:binding-ids (:val field)])] field)))
          ctx (:children fields)))

(doseq [[head kind] {'defrecord :record 'deftype :deftype}]
  (defmethod special head [ctx node _]
    (let [[target fields & declarations] (args-of node)]
      (when (env/factory-shape? target fields)
        (let [class-name (get-in ctx [:env :source-class-imports :local (get-in ctx [:file :ns]) (:val target)])
              body-ctx (assoc (bind-type-fields ctx fields) :enclosing-source-class class-name)]
          (check-instance-methods body-ctx declarations nil kind))))
    t/unknown))

(defn- extension-target [ctx target]
  (case (:op target)
    :nil {:receiver t/nil-t}
    :sym (when-let [class-name (t/resolve-class (get-in ctx [:file :imports]) (:val target))]
           {:receiver (jvm-value-type class-name) :class-name class-name})
    nil))

(defmethod special 'extend-type [ctx node _]
  (let [[target & groups] (args-of node)
        {:keys [receiver class-name]} (extension-target ctx target)]
    (when (and target (nil? receiver))
      (unchecked-protocol! ctx target :unknown-extension-target "the extend-type receiver class could not be resolved"))
    (doseq [[protocol methods] (method-groups groups #{:sym})]
      (if (get-in ctx [:env :protocols (qualified-var (:file ctx) (:val protocol))])
        (check-protocol-group ctx protocol methods receiver :extend-type class-name)
        (unchecked-protocol! ctx protocol :unresolved-protocol-target
                             (str "protocol " (:val protocol) " could not be resolved")))))
  t/nil-t)

(defmethod special 'extend-protocol [ctx node _]
  (let [[protocol & groups] (args-of node)]
    (when (= :sym (:op protocol))
      (if (get-in ctx [:env :protocols (qualified-var (:file ctx) (:val protocol))])
        (doseq [[target methods] (method-groups groups #{:sym :nil})
                :let [{:keys [receiver class-name]} (extension-target ctx target)]]
          (when (nil? receiver)
            (unchecked-protocol! ctx target :unknown-extension-target "the extend-protocol receiver class could not be resolved"))
          (check-protocol-group ctx protocol methods receiver :extend-protocol class-name))
        (unchecked-protocol! ctx protocol :unresolved-protocol-target
                             (str "protocol " (:val protocol) " could not be resolved")))))
  t/nil-t)

(defn- direct-extension-receiver [ctx target]
  (when (and (empty? (:directives target)) (not (env/tag-node target)))
    (case (:op target)
      :nil t/nil-t
      :sym (some-> (class-symbol-name ctx target) t/class-type)
      :list (when-let [^Class cls (literal-for-name-class ctx target)]
              (t/class-type (.getName cls)))
      nil)))

(defn- literal-extension-methods [method-map]
  (when (and (= :map (:op method-map)) (empty? (:directives method-map)) (not (env/tag-node method-map)))
    (let [entries (partition 2 (:children method-map))]
      (when (every? (fn [[k]] (and (= :kw (:op k)) (literal-node? k) (simple-keyword? (:val k)))) entries)
        entries))))

(defn- inline-extension-method [ctx key f]
  (let [[_ & parts] (:children f)]
    (when (and (#{'fn 'fn*} (proofs/builtin-head ctx f)) (#{:vector :list} (:op (first parts))))
      (assoc f :children (into [(assoc key :op :sym :val (symbol (name (:val key))))] parts)))))

(defn- check-extension-method-value [ctx protocol receiver key f]
  (let [env (:env ctx)
        full (qualified-var (:file ctx) (:val protocol))
        method (symbol (name (:val key)))
        {:keys [var arities]} (get-in env [:protocols full method])
        contracts (get-in env [:vars var :contract-arities])
        expected (vec (for [n arities
                            :let [contract (merge-implementation-contracts n (filter #(= n (count (:params %))) contracts))]
                            :when contract]
                        {:params (assoc (:params contract) 0 receiver) :ret (:ret contract)}))
        context (when (and (seq expected) (callback-node? ctx f))
                  {:t :fn :arities expected})
        actual (t/resolve-t env (infer ctx f context))]
    (if-not var
      (report! ctx key "TSP430-01" (str "invalid method " (:val key) " for protocol " full))
      (do
        (record-var-use! ctx var key :implementation)
        (if (and (= :fn (:t actual)) (seq (:arities actual)))
          (let [accepted (into #{} (filter #(t/dispatch-arity (:arities actual) %)) arities)
                expected (filterv #(contains? accepted (count (:params %))) expected)]
            (cond
              (empty? accepted)
              (report! ctx f "TSP430-01" (str var " requires an implementation accepting " (str/join " or " (sort arities)) " argument(s)"))
              (seq expected)
              (assignable! ctx f actual {:t :fn :arities expected})))
          (assignable! ctx f actual (t/class-type "clojure.lang.IFn")))))
    actual))

(defmethod special 'extend [ctx node _]
  (let [[target & groups] (args-of node)
        receiver (direct-extension-receiver ctx target)]
    (if-not target
      (do (report! ctx node "TSP2554" "extend expects a class or nil") t/unknown)
      (let [target-type (infer ctx target)]
        (if (and receiver (even? (count groups)))
          (doseq [[protocol method-map] (partition 2 groups)]
            (if-let [methods (when (and (= :sym (:op protocol)) (empty? (:directives protocol))
                                        (not (env/tag-node protocol)) (not (contains? (:locals ctx) (:val protocol)))
                                        (get-in ctx [:env :protocols (qualified-var (:file ctx) (:val protocol))]))
                               (literal-extension-methods method-map))]
              (let [entries (mapv (fn [[key f]] [key f (inline-extension-method ctx key f)]) methods)]
                (check-protocol-group ctx protocol (keep #(nth % 2) entries) receiver :extend)
                (doseq [[key f form] entries :when (nil? form)]
                  (check-extension-method-value ctx protocol receiver key f)))
              (do (infer ctx protocol)
                  (infer ctx method-map)
                  (unchecked-protocol! ctx method-map :computed-protocol-extension
                                       "extend needs a resolved protocol and literal method keys for body checking"))))
          (do (run! #(infer ctx %) groups)
              (if (odd? (count groups))
                (report! ctx node "TSP2554" "extend expects protocol and method map pairs")
                (unchecked-protocol! ctx target :unknown-extension-target "the extend receiver class could not be resolved"))))
        (if (= t/never target-type) t/never t/nil-t)))))

(defn- metadata-method [ctx key]
  (when (and (empty? (:directives key)) (not (env/tag-node key)))
    (let [syntax-symbol (:syntax-symbol key)
          method (if syntax-symbol
                   (when-not (str/ends-with? (name syntax-symbol) "#")
                     (qualified-var (:file ctx) syntax-symbol))
                   (parse/quoted-symbol key))
          protocol (get-in ctx [:env :vars method :protocol])
          declaration (when protocol (get-in ctx [:env :protocols protocol (symbol (name method))]))]
      (when (:metadata-dispatch? declaration)
        [(assoc key :op :sym :val protocol) (assoc key :op :kw :val (keyword (name method)))]))))

(defmethod special 'with-meta [ctx node _]
  (let [[value metadata & more] (args-of node)
        plain? #(and (empty? (:directives %)) (not (env/tag-node %)))
        entries (when (and (empty? more) (#{:map :vector :set} (:op value)) (= :map (:op metadata))
                           (plain? value) (plain? metadata))
                  (mapv (fn [[key f]] [key f (metadata-method ctx key)]) (partition 2 (:children metadata))))]
    (if (some #(nth % 2) entries)
      (let [receiver (infer ctx value)
            method-shapes (volatile! #{})
            values (mapv (fn [[key f [protocol method]]]
                           (if protocol
                             (if-let [inline (inline-extension-method ctx method f)]
                               (do (check-protocol-group ctx protocol [inline] receiver :extend)
                                   (vswap! method-shapes into (map #(into [(:val protocol)] %))
                                           (declared-protocol-methods [inline]))
                                   t/unknown)
                               (let [actual (check-extension-method-value ctx protocol receiver method f)
                                     method-name (symbol (name (:val method)))
                                     arities (get-in ctx [:env :protocols (:val protocol) method-name :arities])]
                                 (vswap! method-shapes into
                                         (for [n arities :when (t/dispatch-arity (:arities actual) n)]
                                           [(:val protocol) method-name n]))
                                 actual))
                             (let [key-type (infer ctx key)
                                   value-type (infer ctx f)]
                               (if (= t/never key-type) t/never value-type))))
                         entries)]
        (if (or (= t/never receiver) (some #{t/never} values))
          t/never
          (assoc receiver :metadata-protocol-methods @method-shapes)))
      ::none)))
