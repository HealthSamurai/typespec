(in-ns 'typespec.check)

;; ---- defn ----

(defn- check-return-contract! [ctx node actual expected implementation]
  (let [env (:env ctx) actual (callback-comparison-type ctx node (eff ctx actual) expected)
        result (t/sub-result env actual expected)
        nested-error (when (= :mismatch (:status result))
                       (or (nested-platform-problem ctx "TSP2322" actual expected result)
                           (nested-type-problem ctx "TSP2322" (or (exact-map-mismatch env actual expected result) result))
                           (map-of-field-problem ctx "TSP2322" actual expected)))
        field-errors (when-not (or nested-error (= :proved (:status result)))
                       (fresh-problems ctx actual expected (:status result)))
        collection-error (when (and (= :mismatch (:status result)) (not nested-error) (empty? field-errors))
                           (collection-problem ctx node actual expected))
        emit (fn [problem]
               (let [[c m extra location] (annotate-schema-problem ctx expected problem)
                     site (problem-site node c location)
                     message (if implementation (str m " (" implementation ")") m)
                     sites (or (::return-origins ctx)
                               (when (and (::malli-result-site ctx) (not= "TSP210-01" c))
                                 [(::malli-result-site ctx)]))
                     extra (cond-> extra
                             (and (seq sites) (not (:related extra)))
                             (assoc :related sites))
                     arguments (mapcat identity extra)]
                 (if-let [owner (when coverage/*state* (coverage/source-key ctx node))]
                   (binding [coverage/*owner* owner] (apply report! ctx site c message arguments))
                   (apply report! ctx site c message arguments))))]
    (when (and coverage/*state* (= :proved (:status result)))
      (coverage/checked! ctx node :return))
    (cond
      (= :proved (:status result))
      ;; Only tracking modes need another comparison with bypass recording.
      (cond
        (or coverage/*state* (::compatibility-bypasses ctx)) (run! emit (raw-problems ctx node actual expected))
        (not (:generic-failure actual)) (run! emit (fresh-problems ctx actual expected :proved)))
      nested-error (emit nested-error)
      (seq field-errors) (run! emit field-errors)
      (= :inconclusive (:status result)) (emit (incomplete-problem ctx actual expected result))
      collection-error (emit (if (= "TSP330-01" (first collection-error))
                               collection-error
                               (assoc collection-error 0 "TSP2322")))
      (and (t/nilable? env actual) (not (t/nilable? env expected)) (t/sub? env (t/remove-nil env actual) expected))
      (let [[origin site] (::parse-branch (meta actual))
            branch? (and origin (= origin (:pos node)) (= (:file site) (:file (:file ctx))))
            reason (if (= :sym (:op node)) (get-in ctx [:why (:val node)])
                       (:message (nullable-parse-site ctx node actual)))]
        (emit (cond-> ["TSP2322" (str "may return nil, but the signature says " (show-ref ctx expected)
                                     (when reason (str ": " reason)))]
                branch? (conj {:related (into [site] (::return-origins ctx))}))))
      :else (if-let [[k opt? tag] (missing-req ctx actual expected)]
              (emit ["TSP2741" (str (if tag (tagged-key-message k tag true)
                                       (str "the returned map has no required key " k " of " (t/show expected)))
                                   (when opt? " (it is optional in the returned map)"))])
              (let [note (mismatch-note ctx actual expected result)]
                (emit (cond-> ["TSP2322" (str "returns " (show-ref ctx actual) ", but the signature says "
                                            (show-ref ctx expected))]
                        note (conj {:related (into [note] (::return-origins ctx))}))))))))

(defn- check-return! [ctx node actual expected & [implementation]]
  (when-not (or (:generic-failure actual) (#{:unknown :any} (:t expected)))
    (timings/measured :return-check
      (check-return-contract! ctx node actual expected implementation))))

(defn- implementation-plans [ctx bodies contracts coverage]
  (let [runtime (mapv (fn [{:keys [params]}]
                        (let [{:keys [fixed rest]} (env/split-params params)]
                          {:node params :params (vec (repeat (count fixed) t/unknown))
                           :rest (when rest t/unknown)}))
                      bodies)]
    (mapv #(if (:keyword-regex? %)
             (t/keyword-regex-plan (:env ctx) runtime % coverage)
             (t/dispatch-plan runtime % coverage))
          contracts)))

(defn- merge-implementation-contracts [n contracts]
  (when (seq contracts)
    {:params (mapv (fn [i] (apply t/union (map #(nth (:params %) i) contracts))) (range n))
     :kwargs (when (every? :kwargs contracts) (apply t/union (map :kwargs contracts)))
     :tail (apply t/union
                  (for [{:keys [params rest] :as contract} contracts]
                    (if rest
                      (let [tail {:t :coll :kind :seq :of (apply t/union rest (drop n params))
                                  :min-count (max 1 (- (t/arity-minimum contract) n))}]
                        (if (= n (t/arity-minimum contract)) (t/union tail t/nil-t) tail))
                      (if (= n (count params))
                        t/nil-t
                        (assoc (t/tuple (subvec params n)) :kind :seq)))))
     :ret (apply t/union (map :ret contracts))}))

(defn- apply-preconditions [ctx facts]
  (let [env (:env ctx)]
    (reduce (fn [ctx [param type test key]]
              (let [ctx (or (when (or key (seq (get-in ctx [:projections param :path])))
                              (first (narrow ctx test)))
                            ctx)]
                (cond-> ctx
                  (and type (nil? key) (contains? (:locals ctx) param))
                  (update-in [:locals param]
                             (fn [current]
                               (cond
                                 (#{:unknown :any} (:t current)) type
                                 (= t/some-t type) (let [present (t/remove-nil env current)]
                                                     (if (= t/never present) current present))
                                 (t/sub? env current type) current
                                 (t/sub? env type current) type
                                 (and (:int-range current) (:int-range type))
                                 (let [overlap (t/intersect-int-ranges [(:int-range current) (:int-range type)])]
                                   (if (= t/never overlap) current overlap))
                                 :else current))))))
            ctx facts)))

(defn- apply-body-preconditions [ctx facts tests]
  (reduce (fn [ctx test]
            (or (first (narrow ctx test)) ctx))
          (apply-preconditions ctx facts) tests))

(defn- check-body-preconditions [ctx params pre facts tests post]
  (when (and (or pre post) (not= :disabled (get-in ctx [:opts :assert-mode])))
    (doseq [test tests] (check-assertion-shape! ctx test nil))
    (when (#{:vector :list} (:op post))
      (doseq [test (:children post)] (check-assertion-shape! ctx test nil))))
  (when (env/malformed-precondition? pre)
    (report! ctx pre "TSP114-04" ":pre must be a sequence of assertions or nil"))
  (let [level (get-in ctx [:opts :levels 'TSP114-03])]
    (when (and pre (not (:quiet ctx)) (or coverage/*state* (#{:warning :error} level)))
      (let [file (assoc (:file ctx) :locals (set (keys (:locals ctx))))]
        (doseq [test (env/unchecked-preconditions (:env ctx) file params pre tests facts)]
          (coverage/uncovered! ctx test :unchecked-precondition)
          (when (#{:warning :error} level)
            (report! ctx test "TSP114-03" "precondition has no complete static type contract" :severity level))))))
  (loop [condition-ctx ctx, [test & more] tests]
    (when test
      (infer condition-ctx test)
      (recur (or (first (narrow condition-ctx test)) condition-ctx) more)))
  (apply-body-preconditions ctx facts tests))

(defn- declared-precondition-type [env root path]
  (reduce (fn [type key]
            (let [fields (map #(when (= :map (:t %)) (get (:req %) key)) (t/members env type))]
              (if (and (seq fields) (every? some? fields))
                (apply t/union fields)
                (reduced nil))))
          root path))

(defn- contract-origin [{:keys [file pos]} label]
  (when (and file pos) [{:file file :pos pos :message label}]))

(defn- check-declared-preconditions! [ctx v facts]
  (when (and (not (:return-only? v)) (or (#{:sig :fdef} (:source v)) (:sidecar? v)))
    (let [env (assoc (:env ctx) :strict-nil true)
          origin (contract-origin (or (:argument-contract v) (:contract v)) "parameter contract")
          warn-partial? (#{:warning :error} (get-in ctx [:opts :levels 'TSP110-02]))]
      (doseq [[param fact test path] facts
              :let [declared (declared-precondition-type env (get-in ctx [:locals param]) path)
                    subject (str "precondition on " param (when path (str " at " (pr-str path))))]
              :when (and declared fact)]
        (cond
          (env/precondition-conflict? env declared fact)
          (report! ctx test "TSP114-02"
                   (str subject " requires " (t/show fact) ", which cannot accept the declared " (t/show declared))
                   :related origin)

          (and warn-partial? (not= :any (:t (t/resolve-t env declared)))
               (= :equal (:status (contracts/compare-types env fact fact)))
               (= :mismatch (:status (t/contract-sub-result env declared fact))))
          (report! ctx test "TSP110-02"
                   (str subject " may reject inputs admitted by " (t/show declared) ", because it requires " (t/show fact))
                   :severity :warning :related origin))))))

(defn- declared-unknown-input [ctx param type reason]
  (if (and (t/explicitly-unknown? type) (not (t/unknown-source type)))
    (unknown-at ctx param type reason (when (= :sym (:op param)) (:val param)))
    type))

(defn- declared-unknown-tail [ctx param tail]
  (letfn [(locate [member]
            (if (and (= :coll (:t member)) (= :seq (:kind member)) (not (:items member)))
              (update member :of #(declared-unknown-input ctx param % :unknown-rest-contract))
              member))]
    (if (= :union (:t tail))
      (update tail :types #(mapv locate %))
      (locate tail))))

(defn- check-defn-body! [ctx v name params body declared implementation]
  (let [{:keys [env file]} ctx
        {:keys [fixed rest]} (env/split-params params)
        inferred-inputs? (or (= :hints (:source v)) (:return-only? v))
        input-origin (contract-origin (when-not (:return-only? v) (or (:argument-contract v) (:contract v)))
                                      "parameter contract")
        body-ctx (reduce (fn [c [i p ty]]
                           (let [sites (or input-origin (get (::env/precondition-origins (meta declared)) i))
                                 ty (env/parameter-body-type ty)
                                 ty (cond
                                      (seq input-origin) (declared-unknown-input c p ty :unknown-parameter-contract)
                                      (and (empty? sites) inferred-inputs?) (untyped-parameter c p ty)
                                      :else ty)
                                 bound (dissoc (bind-pattern (assoc c ::expected-origins sites ::declared-hint? (empty? sites)) p ty)
                                               ::expected-origins ::declared-hint?)]
                             (record! ctx p ty)
                             (if (= :sym (:op p)) (update bound :params (fnil conj #{}) (:val p)) bound)))
                         (dissoc ctx :recur-target :load-time? ::binding-stop)
                         (map vector (range) fixed (:params declared)))
        rest-type (when rest
                    (cond
                      (and (:kwargs declared) (= :map (:op rest))) (:kwargs declared)
                      (:tail declared) (cond->> (:tail declared)
                                         (seq input-origin) (declared-unknown-tail ctx rest))
                      (:rest declared) (arity-body-tail
                                        ctx (count fixed)
                                        (cond-> declared
                                          (seq input-origin)
                                          (update :rest #(declared-unknown-input ctx rest % :unknown-rest-contract))
                                          (and inferred-inputs? (empty? input-origin))
                                          (update :rest #(untyped-rest-element ctx rest %))))
                      :else t/unknown))
        body-ctx (if rest (bind-pattern body-ctx rest rest-type) body-ctx)
        {ret-tag :tag ret-hint :type} (env/return-hint file name params)
        expected (:ret declared)]
    (when ret-hint
      (check-resolved-hint! (assoc ctx ::expected-origins (contract-origin (:contract v) "result contract")
                                  ::declared-hint? (and (= :hints (:source v)) (not (:sidecar? v))))
                            ret-tag ret-hint expected "signature" :return))
    (let [{:keys [forms pre tests post]} (env/function-conditions params body)
          facts (when (seq tests)
                  (seq (env/pre-facts env (assoc file :locals (set (keys (:locals ctx)))) params body)))
          _ (check-declared-preconditions! body-ctx v facts)
          body-ctx (assoc (check-body-preconditions body-ctx params pre facts tests post)
                          :recur-target {:arity (+ (count fixed) (if rest 1 0))})
          actual (infer-bound-body body-ctx forms expected)]
      (when-let [result (last forms)]
        (if (and (= :hints (:source v)) ret-hint (possible-java-downcast? body-ctx actual expected))
          (let [[code message details] (incomplete-problem body-ctx actual expected {:reasons #{:java-downcast}})]
            (apply report! body-ctx result code message (mapcat identity details)))
          (let [site (malli-return-site v)]
            (check-return! (cond-> body-ctx site (assoc ::malli-result-site site))
                           result actual expected implementation)))))))

(defn- check-overloaded-body! [ctx v name params body contracts]
  (let [all-types *types*
        observations (when all-types (atom []))
        fixed (count (:fixed (env/split-params params)))]
    (binding [*types* observations]
      (doseq [contract contracts]
        (check-defn-body! ctx v name params body (merge-implementation-contracts fixed [contract])
                          (str "overload " (t/show {:t :fn :arities [contract]})))))
    (when all-types
      (let [site (juxt :file :pos)
            grouped (group-by site @observations)]
        (swap! all-types into
               (for [id (distinct (map site @observations))
                     :let [entries (get grouped id)
                           contexts (distinct (map :context entries))]]
                 (cond-> (assoc (first entries) :type (apply t/union (map :type entries)))
                   (next contexts) (dissoc :context))))))))

(defn- check-defn [ctx node]
  (when *nested-definition* (vreset! *nested-definition* true))
  (let [file (:file ctx) env (:env ctx)
        parts (env/defn-parts node)
        nm (:name parts)
        sym (symbol (str (:ns file)) (str (:val nm)))
        conditional (conditional-function ctx node)
        ctx (cond-> ctx conditional (update :initialized-vars (fnil conj #{}) sym))
        v (or conditional (get-in env [:vars sym]))
        v (or (:prior-defn v) v)
        ftype (if (= :all (:t (:type v))) (solver/open-rigid (:type v)) (:type v))
        bodies (:arities parts)
        plans (when (and (or (#{:fdef :sig} (:source v)) (:sidecar? v) (:extern-implementation? v))
                         (not (:return-only? v))
                         (or (some :keyword-regex? (:arities ftype))
                             (not-any? #(= :map (:op (:rest (env/split-params (:params %))))) bodies)))
                (implementation-plans ctx bodies (:arities ftype) :total))
        body-contracts (group-by (comp :node first) (mapcat identity plans))]
    (check-tag-resolution! ctx nm :return)
    (when-let [tn (env/tag-node nm)]
      (when (env/primitive-tag? tn)
        (report! ctx tn "TSP7021"
                 (str "a hint on the name is not a return type: write (defn " (:val nm) " ^" (:val tn) " [...] ...)"))))
    (when (and (:strict (:opts ctx)) (not (:private? parts))
               (or (= :hints (:source v)) (:return-only? v))
               (some (fn [a] (or (= :unknown (:t (:ret a))) (some #(= :unknown (:t %)) (:params a))
                                 (and (::strict-scope (:opts ctx)) (= :unknown (:t (:rest a)))))) (:arities ftype)))
      (report! ctx nm "TSP7010" (str "public function " (:val nm) " has no signature: add s/fdef, {:t/sig '[...]} or type hints")))
    (when (some nil? plans)
      (report! ctx nm "TSP2790" (str "implementation of " (:val nm) " does not accept every arity in " (t/show ftype))))
    (doseq [{:keys [params body]} bodies
            :let [{:keys [fixed rest]} (env/split-params params)
                  contracts (distinct (map second (get body-contracts params)))
                  _ (binding-syntax! ctx params true)
                  declared (if plans
                             (merge-implementation-contracts (count fixed) contracts)
                             (or (first (filter #(and (= (count fixed) (count (:params %)))
                                                    (= (boolean rest) (boolean (or (:rest %) (:kwargs %)))))
                                              (:arities ftype)))
                                 (first (filter #(= (count fixed) (count (:params %))) (:arities ftype)))))]]
      (check-primitive-arity! ctx params fixed rest)
      (check-tag-resolution! ctx params :return)
      (cond
        (nil? declared)
        (report! ctx params "TSP2790" (str "the signature of " (:val nm) " has no arity with " (count fixed) " parameter(s)"))
        (<= 2 (count contracts) 8)
        (check-overloaded-body! ctx v nm params body contracts)
        :else
        (do (when (> (count contracts) 8)
              (overload-gap! ctx params :overload-budget "the implementation has more than eight overloads to check"))
            (let [inputs (get-in env [::private-argument-inputs (:file file) sym])
                  declared (reduce-kv (fn [arity index input]
                                        (let [expected (get (:params arity) index)]
                                          (if (or (= :unknown (:t expected))
                                                  (and (or (array-component expected)
                                                           (= "java.util.regex.Matcher" (:name expected)))
                                                       (= :proved (:status (t/sub-result env input expected)))))
                                            (assoc-in arity [:params index] input)
                                            arity)))
                                      declared inputs)]
              (check-defn-body! ctx v nm params body declared nil)))))
    t/unknown))

(defmethod special 'defn [ctx node _] (check-defn ctx node))
(defmethod special 'defn- [ctx node _] (check-defn ctx node))

(defn- qualified-var [file sym]
  (let [resolved (env/resolve-sym file sym)]
    (if (qualified-symbol? resolved) resolved (symbol (str (:ns file)) (name resolved)))))

(defn- dispatch-leaf-class [leaf]
  (let [primitive (if (= :lit (:t leaf)) (:name (t/lit-prim (:val leaf))) (:name leaf))]
    (cond
      (= :class (:t leaf)) (t/load-class (:name leaf))
      (and (#{:prim :lit} (:t leaf)) (#{:string :boolean :keyword :symbol :uuid} primitive))
      (t/load-class (t/prim->class primitive)))))

(defn- disjoint-dispatch-classes? [^Class a ^Class b]
  (and (not (.isAssignableFrom a b)) (not (.isAssignableFrom b a))
       ;; Arrays of different interface types can have a common subtype.
       (not (or (.isArray a) (.isArray b)))
       (or (and (not (.isInterface a)) (not (.isInterface b)))
           (java.lang.reflect.Modifier/isFinal (.getModifiers a))
           (java.lang.reflect.Modifier/isFinal (.getModifiers b)))))

(defn- class-dispatch-filter [ctx dispatch]
  (if (and (= :nil (:op dispatch)) (literal-node? dispatch))
    (fn [leaf]
      (let [nil-type (nil-part (:env ctx) leaf)]
        (when-not (= t/never nil-type) nil-type)))
    (when-let [class-name (class-symbol-name ctx dispatch)]
      (when-let [^Class target (t/load-class class-name)]
        (when-not (.isPrimitive target)
          (fn [leaf]
            (let [receiver (dispatch-leaf-class leaf)]
              (when-not (and receiver (disjoint-dispatch-classes? target receiver))
                (first (instance-parts ctx class-name leaf))))))))))

(defn- dispatch-literal [normalize-keyword? leaf]
  (case (:t leaf)
    :lit (if normalize-keyword? (keyword (:val leaf)) (:val leaf))
    :nil (if normalize-keyword? nil ::nonliteral-dispatch)
    ::nonliteral-dispatch))

(defn- project-dispatch-argument [ctx types {:keys [arity index path default kind normalize-keyword?]} dispatch]
  (let [class? (= :class kind)
        literal-kind (if normalize-keyword?
                       (when (and (simple-keyword? (:val dispatch)) (not (:guards-disabled? ctx))
                                  (proofs/stable-collection-callable? ctx 'clojure.core/keyword))
                         #(or (nil? %) (simple-keyword? %)))
                       (case (:op dispatch)
                         :str string?
                         :kw (when (simple-keyword? (:val dispatch)) keyword?)
                         nil))
        narrow (when (and (= arity (count types)) (not= default (:val dispatch)))
                 (if class?
                   (class-dispatch-filter ctx dispatch)
                   (when (and literal-kind (literal-node? dispatch))
                     #(when (= (:val dispatch) (dispatch-literal normalize-keyword? %)) %))))]
    (if narrow
      (let [original (nth types index)
            alternatives (path-alternatives ctx original path class?)
            exact-leaf? (fn [[leaf]] (literal-kind (dispatch-literal normalize-keyword? leaf)))]
        (if (and (seq alternatives) (or class? (every? exact-leaf? alternatives)))
          (when-let [matches (seq (keep (fn [[leaf rebuild]] (some-> (narrow leaf) rebuild)) alternatives))]
            (assoc types index (t/with-assumption (apply t/union matches) (t/assumption original))))
          types))
      types)))

(defn- dispatch-argument-types [ctx types {:keys [arity kind positions] :as selector} dispatch]
  (if (= :class-vector kind)
    (if (and (not (:guards-disabled? ctx)) (= arity (count types))
             (= :vector (:op dispatch)) (empty? (:directives dispatch))
             (not (env/tag-node dispatch)) (= (count positions) (count (:children dispatch))))
      (reduce (fn [args [position value]]
                (let [{:keys [index operator]} position
                      sym (case operator class 'clojure.core/class type 'clojure.core/type nil)]
                  (if (and sym (proofs/stable-collection-callable? ctx sym))
                    (case operator
                      class (or (project-dispatch-argument ctx args {:arity arity :index index :kind :class
                                                                     :default ::no-default} value)
                                args)
                      ;; type can use metadata instead of the actual JVM class.
                      type (let [class-name (class-symbol-name ctx value)]
                             (if-let [^Class klass (and class-name (t/load-class class-name))]
                               (let [actual (get args index)
                                     present (t/remove-nil (assoc (:env ctx) :strict-nil true) actual)]
                                 (if (or (.isPrimitive klass) (= t/never present))
                                   args
                                   (assoc args index (t/non-nil-leaf present))))
                               args)))
                    args)))
              types (map vector positions (:children dispatch)))
      types)
    (project-dispatch-argument ctx types selector dispatch)))

(defn- finite-multimethod-inputs [env signature {:keys [arity index path kind normalize-keyword?]}]
  (when (and (not (#{:class :class-vector} kind)) (seq (:arities signature))
             (or (not normalize-keyword?) (proofs/stable-proof-var? env 'clojure.core/keyword)))
    (let [ctx {:env (assoc env :strict-nil true)}
          choices (map (fn [{:keys [params rest kwargs]}]
                         (when (and (nil? rest) (nil? kwargs) (= arity (count params)) (< index arity))
                           (when-let [paths (seq (path-alternatives ctx (nth params index) path))]
                             (let [values (map #(dispatch-literal normalize-keyword? (first %)) paths)]
                               (when (every? #(or (string? %) (simple-keyword? %)
                                                  (and normalize-keyword? (nil? %))) values)
                                 values)))))
                       (:arities signature))]
      (when (every? some? choices)
        (let [keys (into #{} cat choices)]
          (when (<= 1 (count keys) 64) keys))))))

(defn- multimethod-snapshot-issue! [opts site code reason message related]
  (when-not (contains? (::dependency-paths opts) (:file site))
    (let [ctx {:opts opts :file {:file (:file site)}}]
      (coverage/uncovered! ctx site reason)
      (when (#{:warning :error} (get-in opts [:levels (symbol code)]))
        (report! ctx site code message :severity :warning :reasons #{reason} :related related)))))

(defn- check-multimethod-snapshots! [env opts]
  (when (or coverage/*state*
            (some #(#{:warning :error} (get-in opts [:levels %])) '[TSP440-01 TSP440-02 TSP440-04]))
    (let [position (juxt :file (comp :row :pos) (comp :col :pos))
          registrations (:multimethod-registrations env)]
      (doseq [[sym declarations] (sort-by key (:multimethod-declarations env))
              :let [[declaration & others] (sort-by position declarations)
                    selector (get-in env [:multimethod-dispatches sym])
                    methods (sort-by position (get registrations sym))
                    [literal computed] ((juxt filter remove) #(contains? % :dispatch) methods)
                    by-value (group-by :dispatch literal)
                    contract (get-in env [:vars sym])]]
        (doseq [method computed]
          (multimethod-snapshot-issue! opts method "TSP440-04" :computed-multimethod-key
                                     (str "the dispatch value of a method of " sym " is computed") []))
        (doseq [[k entries] (sort-by (comp pr-str key) by-value)
                :let [per-file (map last (partition-by :file entries))
                      [first-entry & conflicts] per-file]
                conflict conflicts]
          (multimethod-snapshot-issue! opts conflict "TSP440-02" :duplicate-multimethod-key
                                     (str "multiple files register " (pr-str k) " for " sym)
                                     (contract-origin first-entry "other method registration")))
        (if-not selector
          (multimethod-snapshot-issue! opts declaration "TSP440-04"
                                     (cond (seq others) :redeclared-multimethod
                                           (:reason declaration) (:reason declaration)
                                           :else :changed-multimethod-root)
                                     (str "the selected sources do not establish a dispatch projection for " sym)
                                     (vec (mapcat #(contract-origin % "other multimethod declaration") others)))
          (when (and (empty? computed) (not (contains? by-value (:default selector))))
            (if-let [keys (finite-multimethod-inputs env (:type contract) selector)]
              (let [missing (sort-by pr-str (remove #(contains? by-value %) keys))]
                (when (seq missing)
                  (multimethod-snapshot-issue! opts declaration "TSP440-01" :missing-multimethod-keys
                                             (str "the selected sources have no exact method or default for "
                                                  (str/join ", " (map pr-str missing)) " in " sym)
                                             (contract-origin (or (:contract contract) contract) "input contract"))))
              (multimethod-snapshot-issue! opts declaration "TSP440-04" :unproved-multimethod-domain
                                         (str "the dispatch domain of " sym " is not a supported finite set") []))))))))

(defn- untyped-method-tail [ctx param]
  (t/union t/nil-t (assoc (coll-of :seq (untyped-rest-element ctx param t/unknown)) :min-count 1)))

(defmethod special 'defmethod [ctx node _]
  (let [{:keys [target dispatch local-name arities]} (env/defmethod-parts node)
        {:keys [env file]} ctx
        core-target (#{'clojure.core/print-method 'clojure.core/print-dup} (proofs/guard-symbol ctx target))
        sym (or core-target
                (when (and (= :sym (:op target)) (not (contains? (:locals ctx) (:val target))))
                  (qualified-var file (:val target))))
        shared (get-in env [:vars sym])
        {contracts :arities return-only :ret} (or (when (or (#{:fdef :extern} (:source shared)) (:sidecar? shared))
                                                   (:type shared))
                                                 (get core/table core-target))
        selector (when-let [selector (get-in env [:multimethod-dispatches sym])]
                   (when (or (not= :class-vector (:kind selector)) (proofs/stable-proof-var? env sym))
                     selector))
        plans (implementation-plans ctx arities contracts :partial)
        by-params (group-by (comp :node first) (mapcat identity plans))
        description (when (or contracts return-only)
                      (str "defmethod " sym " " (parse/unparse dispatch) ", "
                           (cond
                             (:sidecar? shared) "sidecar"
                             (= :extern (:source shared)) "extern"
                             core-target "core"
                             :else "s/fdef")))
        malli-return (::macros/malli-method-return-type node)
        ctx (cond-> (dissoc ctx :recur-target :load-time?)
              local-name (bind (:val local-name) t/unknown :declaration local-name))]
    (when sym (record-var-use! ctx sym target :implementation))
    (doseq [{:keys [params body]} arities
            :let [{:keys [fixed rest]} (env/split-params params)
                  choices (map second (get by-params params))
                  choices (if (and selector (not (#{:class :class-vector} (:kind selector))) (nil? rest) (next choices))
                            (or (seq (filter #(dispatch-argument-types ctx (:params %) selector dispatch) choices))
                                choices)
                            choices)
                  expected (or (when return-only {:ret return-only})
                               (merge-implementation-contracts (count fixed) choices))
                  types (mapv (fn [param shared-type]
                                (if (and shared-type (not (#{:unknown :any} (:t shared-type))))
                                  shared-type
                                  (or (:declared-parameter-type param) shared-type (env/pattern-type env file param))))
                              fixed (concat (:params expected) (repeat nil)))
                  types (if (and selector (nil? rest)
                                 (or (:params expected) (#{:class :class-vector} (:kind selector))
                                     (:declared-parameter-type (get fixed (:index selector)))))
                          (or (dispatch-argument-types ctx types selector dispatch) types)
                          types)
                  method-ctx (reduce (fn [c [param type]]
                                       (when (or expected (:declared-parameter-type param)) (record! c param type))
                                       (bind-pattern c param (if (:params expected)
                                                               type
                                                               (untyped-parameter c param type))))
                                     ctx (map vector fixed types))
                  method-ctx (if rest
                               (bind-pattern method-ctx rest
                                             (if (= :map (:op rest))
                                               (or (:kwargs expected) (env/pattern-type env file rest))
                                               (or (:tail expected) (untyped-method-tail ctx rest))))
                               method-ctx)
                  actual (infer-body method-ctx body)
                  position (or (last body) params)]]
      (when expected
        (check-return! (assoc method-ctx ::return-origins
                              (contract-origin (or (:contract shared) shared) "multimethod contract"))
                       position actual (:ret expected) description))
      (when (and malli-return
                 (or (nil? (:ret expected))
                     (not= (t/resolve-t env (:ret expected)) (t/resolve-t env malli-return))))
        (check-return! method-ctx position actual malli-return
                       (str "defmethod " sym " " (parse/unparse dispatch) ", Malli"))))
    t/unknown))
