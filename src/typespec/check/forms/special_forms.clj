(in-ns 'typespec.check)

;; ---- special forms ----

(defmulti special (fn [_ctx _node head] head) :default ::none)

(defn- special-rule [head]
  (let [^MultiFn dispatch special
        methods (.getMethodTable dispatch)]
    (when-let [rule (or (get methods head)
                        ;; A symbol with no ancestors cannot inherit a method.
                        (when (or (not (symbol? head))
                                  (get (:ancestors @(.hierarchy dispatch)) head))
                          (.getMethod dispatch head)))]
      (when (not= rule (get methods ::none)) rule))))

(doseq [head env/potemkin-import-macros]
  (defmethod special head [ctx node _]
    (let [imports (env/imported-vars head node)]
      (doseq [{:keys [source node]} imports
              :when (qualified-symbol? (env/resolve-sym (:file ctx) source))]
        (resolve-var ctx source node))
      (cond
        (seq imports) (t/class-type "clojure.lang.Var")
        (and (#{'potemkin/import-vars 'potemkin.namespaces/import-vars} head)
             (empty? (args-of node))) t/nil-t
        :else t/unknown))))
(defmethod special ::none [_ _ _] ::none)

(defn- regex-match-type [{groups :regex-groups required :regex-required-groups decimals :regex-decimals}]
  (let [text (fn [i] (if-let [kind (get decimals i)]
                       (assoc (t/prim :string) :decimal-text kind)
                       (t/prim :string)))]
    (if (zero? groups)
      (text 0)
      (t/tuple (into [(text 0)]
                     (map #(if (contains? required %) (text %) (t/union (text %) t/nil-t)))
                     (range 1 (inc groups)))))))

(defn- regex-literal-type [node]
  (let [facts (when (and (empty? (:directives node)) (not (env/tag-node node)))
                (some-> (:pattern node) regex/capture-facts))]
    (merge (t/class-type "java.util.regex.Pattern") facts)))

(defn- fresh-matcher-pattern [ctx node matcher-type]
  (when (and (= :list (:op node)) (= "java.util.regex.Matcher" (:name matcher-type))
             (not (:guards-disabled? ctx)) (empty? (:directives node)) (not (env/tag-node node)))
    (let [[operator receiver match-input & extra] (:children node)
          head (proofs/builtin-head ctx node)
          sym (:val operator)
          pattern (cond
                    (= 're-matcher head)
                    (when (and match-input (empty? extra)
                               (not (get-in ctx [:env :var-declarations 'clojure.core/re-matcher :root-may-change?])))
                      receiver)

                    (or (= '.matcher head)
                        (and (symbol? sym) (= ".matcher" (name sym))
                             (= "java.util.regex.Pattern" (java-static? ctx sym))))
                    (when (and match-input (empty? extra)) receiver)

                    (= '. head)
                    (when (and (= 'matcher (:val match-input)) (= 1 (count extra))) receiver))]
      (when pattern
        (let [type (t/resolve-t (:env ctx) (quietly ctx pattern))]
          (when (= "java.util.regex.Pattern" (:name type)) type))))))

(defn- regex-match-function-type [type arity pattern result-type total?]
  (let [groups (:regex-groups pattern)]
    (if (and (some? groups) (< groups map-path-budget))
      (let [result (result-type (regex-match-type pattern))
            ret (if total? result (t/union t/nil-t result))]
        (update type :arities
                (fn [arities]
                  (mapv #(if (= arity (t/arity-minimum %)) (assoc % :ret ret) %) arities))))
      type)))

(defn- checked-regex-match [ctx node operation result-type]
  (let [head (first (:children node))
        args (args-of node)
        {:keys [type]} (read-var ctx (:val head) head :call)
        arg-types (mapv #(infer ctx %) args)
        arity (count args)
        pattern (case arity
                  2 (t/resolve-t (:env ctx) (first arg-types))
                  1 (when (= 're-find operation)
                      (fresh-matcher-pattern ctx (first args) (t/resolve-t (:env ctx) (first arg-types))))
                  nil)
        total? (and (= 're-matches operation) (:regex-total? pattern)
                    (not (:guards-disabled? ctx))
                    (proofs/stable-collection-callable? ctx 'clojure.core/re-matches)
                    (let [env (:env ctx)
                          text (eff ctx (second arg-types))
                          present (t/remove-nil env text)]
                      ;; A nil input throws. Keep checking the original argument below.
                      (and (not (t/assumption text)) (not= t/never present)
                           (= :proved (:status (t/contract-sub-result env present (t/prim :string)))))))
        type (regex-match-function-type type arity pattern result-type total?)]
    (call-fn ctx node (str (:val head)) type args arg-types)))

(doseq [head '[re-find re-matches]]
  (defmethod special head [ctx node operation]
    (checked-regex-match ctx node operation identity)))

(defmethod special 're-seq [ctx node operation]
  (checked-regex-match ctx node operation #(length/with-bounds {:t :coll :kind :seq :of %} 1 nil)))

(defmethod special 're-pattern [ctx node _]
  (let [head (first (:children node))
        args (args-of node)
        {:keys [type]} (read-var ctx (:val head) head :call)
        arg-types (mapv #(infer ctx %) args)
        ret (call-fn ctx node (str (:val head)) type args arg-types)
        source (when (= 1 (count args)) (t/resolve-t (:env ctx) (first arg-types)))
        facts (if (and (= :lit (:t source)) (string? (:val source)))
                (regex/capture-facts (:val source))
                (select-keys source [:regex-groups :regex-required-groups :regex-total? :regex-decimals]))]
    (cond-> ret
      (and (seq facts) (= "java.util.regex.Pattern" (:name ret))) (merge facts))))

(defn- literal-regex-alternatives [pattern]
  (when (and pattern (<= (count pattern) 256))
    (let [alternatives (re-seq #"(?:\\[\\|.*+?()\[\]{}^$nrtfae]|[^\\|.*+?()\[\]{}^$])+" pattern)]
      (when (and (seq alternatives) (= pattern (str/join "|" alternatives)))
        (mapv #(str/replace % #"\\(.)"
                            (fn [[_ ch]] (get {"n" "\n" "r" "\r" "t" "\t" "f" "\f"
                                               "a" "\u0007" "e" "\u001b"} ch ch)))
              alternatives)))))

(defn- regex-replacement-keys [ctx operation pattern text]
  (when-let [alternatives (literal-regex-alternatives (:pattern pattern))]
    (let [{:keys [t val]} (t/resolve-t (:env ctx) text)]
      (if (and (= :lit t) (string? val) (<= (count val) 4096))
        ;; The restricted pattern contains only literal strings and alternation.
        (let [matches (re-seq (Pattern/compile (:pattern pattern)) val)]
          (distinct (if (= operation 'clojure.string/replace-first) (take 1 matches) matches)))
        (distinct alternatives)))))

(defn- regex-replacement-map-signature [ctx operation pattern text replacement source input]
  (when (and (= (t/prim :string) input) (spread-map-target? (t/members (:env ctx) source)))
    (when-let [keys (regex-replacement-keys ctx operation pattern text)]
      (let [values (map #(apply-map-lookup ctx replacement "replacement map" source [(t/lit %)]) keys)]
        {:t :fn :arities [{:params [input] :ret (apply t/union values)}]}))))

(defn- check-replacement-groups! [ctx node operation text pattern groups replacement]
  (when (and (= :str (:op replacement)) (empty? (:directives replacement))
             (not (env/tag-node replacement)) (not (:guards-disabled? ctx))
             (proofs/stable-collection-callable? ctx operation))
    (when-let [[kind reason] (regex/replacement-problem groups (:val replacement))]
      (let [group? (= :group kind)
            expected (if group? (::expected-bad-group ctx) (::expected-bad-replacement ctx))
            matches (regex-replacement-keys ctx operation pattern text)]
        (when-not (or (identical? node expected) (and (some? matches) (empty? matches)))
          (report! ctx replacement "TSP2345"
                   (str reason ". A match would throw "
                        (if group? "IndexOutOfBoundsException" "IllegalArgumentException"))))))))

(declare ^:private string-transform-bounds)

(defn- equal-width-string-replacement? [match replacement]
  (and (every? #(and (empty? (:directives %)) (not (env/tag-node %))) [match replacement])
       (case [(:op match) (:op replacement)]
         [:char :char] true
         [:str :str] (= (count (:val match)) (count (:val replacement)))
         false)))

(doseq [operation '[clojure.string/replace clojure.string/replace-first]]
  (defmethod special operation [ctx node _]
    (let [[text pattern replacement :as args] (args-of node)
          head (first (:children node))
          {:keys [type]} (read-var ctx (:val head) head :call)]
      (if (not= 3 (count args))
        (call-fn ctx node (str (:val head)) type args)
        (let [text-type (infer ctx text)
              pattern-type (infer ctx pattern)
              shape (t/resolve-t (:env ctx) pattern-type)
              groups (:regex-groups shape)
              input (when (and (some? groups) (< groups map-path-budget))
                      (cond-> (regex-match-type shape)
                        (pos? groups) (vary-meta assoc ::t/tuple-contract true)))
              type (cond-> type
                     input (update :arities
                                   (fn [arities]
                                     (mapv #(if (= :fn (get-in % [:params 2 :t]))
                                              (assoc-in % [:params 2 :arities 0 :params 0] input)
                                              %)
                                           arities))))
              expected (when (and input (callback-node? ctx replacement))
                         (direct-callback-context [input] false))
              replacement-type (infer ctx replacement expected)
              replacement-type (or (regex-replacement-map-signature ctx operation pattern text-type
                                                                   replacement replacement-type input)
                                   replacement-type)
              result (call-fn ctx node (str (:val head)) type args [text-type pattern-type replacement-type])
              bounds (when (and (= 'clojure.string/replace operation) (= :string (:name result))
                                (not (:guards-disabled? ctx)) (proofs/stable-proof-var? (:env ctx) operation)
                                (equal-width-string-replacement? pattern replacement))
                       (string-transform-bounds ctx text-type nil))]
          (when (and groups (not (t/assumption shape)) (not= t/never result))
            (check-replacement-groups! ctx node operation text-type pattern groups replacement))
          (if-let [[lower upper] bounds]
            (t/with-assumption (length/with-bounds result lower upper)
                               (or (t/assumption result) (t/assumption text-type)))
            result))))))

(defmethod special '. [ctx node _]
  (let [[receiver raw-member & trailing :as args] (args-of node)
        grouped? (= :list (:op raw-member))
        [member & arg-nodes] (if grouped? (:children raw-member) (cons raw-member trailing))]
    (cond
      (< (count args) 2)
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" ". expects a receiver and a member")
          t/unknown)

      (not= :sym (:op member))
      (do (infer ctx receiver)
          (run! #(infer ctx %) arg-nodes)
          (report! ctx (or member raw-member) "TSP2345" "Expected a Java member name")
          t/unknown)

      :else
      (let [member-name (name (:val member))
            static-class (dot-static-class ctx receiver)
            field-fallback (when-not grouped? :no-zero-arg-method)]
        (when static-class (record! ctx receiver (t/class-type "java.lang.Class")))
        (cond
          (and (not grouped?) (empty? arg-nodes) (str/starts-with? member-name "-"))
          (let [fname (munge (subs member-name 1))]
            (if static-class
              (java-field-read ctx member static-class fname true)
              (instance-field-read ctx receiver member fname)))

          static-class
          (java-call ctx node member static-class (munge member-name) true arg-nodes field-fallback)

          :else
          (method-call ctx node receiver member (munge member-name) arg-nodes field-fallback))))))

(defmethod special '.. [ctx node _]
  (let [[receiver & members] (args-of node)]
    (if (seq members)
      (infer ctx (reduce (fn [target member]
                           {:op :list :pos (:pos member) :synthetic true
                            :children [{:op :sym :val '.} target member]})
                         receiver members))
      (do (report! ctx node "TSP2554" ".. expects a receiver and at least one member")
          t/unknown))))

(doseq [h diagnostics/opaque-declarations]
  (defmethod special h [_ _ _] t/unknown))

(defmethod special 'clojure.spec.alpha/with-gen [ctx node _]
  (let [inputs (mapv #(infer ctx %) (args-of node))]
    (cond
      (not= 2 (count inputs))
      (do (report! ctx node "TSP2554" "s/with-gen expects two arguments") t/unknown)

      (some #{t/never} inputs) t/never
      :else t/unknown)))

(defmethod special 'clojure.spec.alpha/conform [ctx node _]
  (let [[spec value :as args] (args-of node)]
    (if (= 2 (count args))
      (let [spec-type (infer ctx spec)
            value-type (infer ctx value)
            form (when (or (and (= :kw (:op spec)) (literal-node? spec))
                           (#{'clojure.spec.alpha/or 'clojure.spec.alpha/spec
                              'clojure.spec.alpha/and 'clojure.spec.alpha/with-gen
                              'clojure.spec.alpha/nonconforming 'clojure.spec.alpha/nilable
                              'clojure.spec.alpha/keys 'clojure.spec.alpha/tuple
                              'clojure.spec.alpha/merge 'clojure.spec.alpha/map-of
                              'clojure.spec.alpha/coll-of}
                            (proofs/builtin-head ctx spec)))
                   (parse/node->data spec))
            plan (spec-predicate-plan ctx 'clojure.spec.alpha/conform args)
            result (when (and form (not plan))
                     (conform/value-result (:env ctx)
                                            (assoc (env/type-ctx (:file ctx) nil)
                                                   :locals (:locals ctx)
                                                   :defined-symbols (get-in ctx [:env :ns-defs (get-in ctx [:file :ns])]))
                                            form))]
        (when (and *spec-uses* (qualified-keyword? form) (not (:quiet ctx)) (not (:synthetic node)))
          (swap! *spec-uses* conj {:spec form :kind :conform :file (get-in ctx [:file :file]) :pos (:pos spec)}))
        (cond
          (some #{t/never} [spec-type value-type]) t/never
          plan
          (let [strict (assoc-in ctx [:env :strict-nil] true)
                [yes no] (conform-parts strict plan (eff strict value-type))]
            (t/with-assumption
             (if (= no t/never) yes (t/union yes (t/lit conform/invalid-key)))
             (t/assumption value-type)))
          :else (or result t/unknown)))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "s/conform expects two arguments")
          t/unknown))))

(defmethod special 'clojure.spec.alpha/invalid? [ctx node _]
  (let [[value :as args] (args-of node)]
    (if (= 1 (count args))
      (let [leaves (t/members (:env ctx) (eff ctx (infer ctx value)))
            parts (map #(invalid-parts ctx %) leaves)]
        (apply t/union (concat (when (some first parts) [(t/lit true)])
                               (when (some second parts) [(t/lit false)]))))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "s/invalid? expects one argument")
          t/unknown))))

(defn- var-object-type [sym]
  (assoc (t/class-type "clojure.lang.Var") :var-symbols #{sym}))

(defn- var-reference [ctx args]
  (if-let [target (var-reference-target args)]
    (let [{:keys [sym]} (resolve-var (assoc ctx :var-reference? true) (:val target) target)]
      (record-var-use! ctx sym target :var)
      (var-object-type sym))
    t/unknown))

(defmethod special 'var [ctx node _]
  (var-reference ctx (args-of node)))

(defn- untyped-source-var [ctx sym type]
  (let [env (:env ctx)
        [multimethod & others] (get-in env [:multimethod-declarations sym])
        multimethod (when (and (empty? others) (proofs/stable-proof-var? env sym)) multimethod)
        {:keys [file pos]} (or multimethod (env/stable-var-initializer env sym))]
    (when (and file pos)
      (t/with-unknown-source type
                            {:reason (if multimethod :missing-multimethod-signature :missing-source-var-type)
                             :file file :pos pos :symbol (str sym)}))))

(defn- untyped-dynamic-var [ctx sym type]
  (let [env (:env ctx)]
    (when (get-in env [:var-declarations sym :dynamic?])
      (let [{:keys [file pos]} (env/unique-var-initializer env sym)]
        (when (and file pos)
          (t/with-unknown-source type
                                 {:reason :untyped-dynamic-var :file file :pos pos :symbol (str sym)}))))))

(defn- known-var-value [ctx node sym]
  (let [env (:env ctx)
        {:keys [dynamic? tracks-root? initializers root-may-change?]} (get-in env [:var-declarations sym])
        definition (get-in env [:vars sym])]
    (when-not (or dynamic? (dynamic-definition? definition))
      (cond
        (and tracks-root? (not (root-initialized? ctx sym initializers node)))
        (do (report-unbound-var! ctx node sym)
            (unknown-at ctx node t/unknown :possibly-unbound-var sym))

        (and (not root-may-change?) (= 1 (get-in env [:root-definitions sym])))
        (var-type ctx sym)

        (and (not root-may-change?) (contains? core/table sym))
        (lookup-var-type ctx sym)))))

(defn- referenced-var-value
  ([ctx node member] (referenced-var-value ctx node member nil))
  ([ctx node member fallback]
   (when (and (:var-symbols member) (not (:guards-disabled? ctx)))
     (let [opaque-read? (= :unknown (:t fallback))
           value (apply t/union (map (fn [sym]
                                      (or (known-var-value ctx node sym)
                                          (when opaque-read?
                                            (or (when-let [value (untyped-dynamic-var ctx sym t/unknown)]
                                                  (when-not (probe ctx #(lookup-var-type % sym)) value))
                                                (untyped-source-var ctx sym t/unknown)))
                                          t/unknown))
                                     (:var-symbols member)))]
       (if (= :unknown (:t value))
         (when (and opaque-read? (t/unknown-source value))
           (t/with-unknown-source fallback (t/unknown-source value)))
         (t/with-assumption value (t/assumption member)))))))

(defn- list-value-type [ctx items]
  (assoc (t/tuple items (literal-element-type ctx items))
         :kind :seq
         :jvm-class (if (seq items) "clojure.lang.PersistentList" "clojure.lang.PersistentList$EmptyList")))

(defn- quoted-data-type [ctx node]
  (let [children (:children node)]
    (case (:op node)
      (:sym :kw :str :num :bool) (t/lit (:val node))
      :nil t/nil-t
      :char (t/character-literal (:val node))
      :uuid (t/prim :uuid)
      :list (list-value-type ctx (mapv #(quoted-data-type ctx %) children))
      :vector (let [items (mapv #(quoted-data-type ctx %) children)]
                (t/tuple items (literal-element-type ctx items)))
      :map (let [pairs (partition 2 children)
                 keys (map (fn [[k]] (if (#{:sym :kw :str :bool} (:op k)) (:val k) (integer-map-key k))) pairs)]
             (if (every? some? keys)
               (assoc empty-map-shape :req
                      (into (array-map) (map (fn [k [_ v]] [k (quoted-data-type ctx v)]) keys pairs)))
               (t/prim :map)))
      :set (t/prim :set)
      :quote (list-value-type ctx [(t/lit 'quote) (quoted-data-type ctx (first children))])
      :var (list-value-type ctx [(t/lit 'var) (quoted-data-type ctx (first children))])
      t/unknown)))

(defmethod special 'quote [ctx node _]
  (quoted-data-type ctx (second (:children node))))

(defn- unary-string-parser [ctx node]
  ;; These parsers reject non-strings with IllegalArgumentException.
  ;; parse-uuid delegates to UUID/fromString, where nil throws NPE.
  (when (= 2 (count (:children node)))
    (when-let [op (string-parsers (proofs/stable-proof-head ctx node))]
      (when (proofs/stable-collection-callable? ctx op) op))))

(defn- core-call-result [ctx node]
  (let [head (first (:children node))
        sym (:val head)
        args (args-of node)
        {:keys [type]} (read-var ctx sym head :call)
        inputs (infer-call-arguments ctx node args (matching-arities type (count args)))]
    ;; Keep the surrounding handler active while evaluating the argument.
    (let [parser (when (::expected-npe ctx) (unary-string-parser ctx node))
          call-ctx (if (and parser (not= parser 'clojure.core/parse-uuid))
                     (dissoc ctx ::expected-npe) ctx)]
      [inputs (call-fn call-ctx node (str sym) type args inputs)])))

(defn- checked-spec-test [ctx node plan index]
  (if plan
    (let [[inputs fallback] (core-call-result ctx node)
          input (nth inputs index)]
      (if (some #{t/never} inputs)
        t/never
        (let [strict (assoc-in ctx [:env :strict-nil] true)
              [yes no] (split-spec-predicate strict plan (eff strict input))]
          (t/with-assumption
           (cond (= t/never yes) (t/lit false)
                 (= t/never no) (t/lit true)
                 :else fallback)
           (t/assumption input)))))
    ::none))

(defmethod special 'clojure.spec.alpha/valid? [ctx node head]
  (checked-spec-test ctx node (spec-predicate-plan ctx head (args-of node)) 1))

(defmethod special 'clojure.spec.alpha/int-in-range? [ctx node _]
  (let [args (args-of node)]
    (checked-spec-test ctx node (when (= 3 (count args)) (integer-range-plan ctx nil (take 2 args))) 2)))

(defn- stable-exception-core-var? [ctx head]
  (let [operator (symbol "clojure.core" (name head))]
    (and (not (:guards-disabled? ctx))
         (not (get-in ctx [:env :var-declarations operator :root-may-change?])))))

(defmethod special 'ex-info [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (if (and (= "clojure.lang.ExceptionInfo" (:name result)) (#{2 3} (count inputs))
             (stable-exception-core-var? ctx 'ex-info))
      (exception-info-value ctx inputs)
      result)))

(doseq [[head [^Class owner key]] {'ex-data [clojure.lang.IExceptionInfo :data]
                                  'ex-message [Throwable :message]
                                  'ex-cause [Throwable :cause]}]
  (defmethod special head [ctx node _]
    (let [[inputs result] (core-call-result ctx node)]
      (if (and (= 1 (count inputs)) (not= t/never result) (stable-exception-core-var? ctx head))
        (let [refined (refine-unary-result
                       ctx (first inputs) result
                       (fn [member]
                         (or (get-in member [:java-exception key])
                             (when (or (= :nil (:t member))
                                       (when-let [^Class actual (known-object-class ctx nil member)]
                                         (not (.isAssignableFrom owner actual))))
                               t/nil-t))))]
          (if (and (= :message key) (t/nilable? (:env ctx) refined))
            (vary-meta refined assoc ::t/nil-reason :exception-message)
            refined))
        result))))

(defmethod special 'instance? [ctx node _]
  (let [[[clazz value :as inputs] result] (core-call-result ctx node)]
    (if (and (= 2 (count inputs)) (not= t/never result) (not (:guards-disabled? ctx)))
      (t/with-assumption (class-instance-result ctx (exact-class-object ctx clazz) (second (args-of node)) value)
                         (t/assumption clazz))
      result)))

(doseq [head '[= not=]]
  (defmethod special head [ctx node _]
    (let [[a b & extra] (args-of node)
          tag-read (when (and b (empty? extra))
                     (cond
                       (and (literal-node? b) (keyword-tag-lookup a (:val b))) a
                       (and (literal-node? a) (keyword-tag-lookup b (:val a))) b))]
      (second (core-call-result (cond-> ctx tag-read (assoc ::tag-read tag-read)) node)))))

(doseq [head '[+ - * / +' -' *']]
  (defmethod special head [ctx node _]
    (second (core-call-result ctx node))))

(doseq [[head [class-name owner]] '{file-seq ["clojure.lang.LazySeq"]
                                   line-seq ["clojure.lang.Cons"]
                                   iterator-seq ["clojure.lang.LazySeq" "java.util.Iterator"]
                                   enumeration-seq ["clojure.lang.EnumerationSeq" "java.util.Enumeration"]}]
  (defmethod special head [ctx node _]
    (let [[inputs result] (core-call-result ctx node)
          env (:env ctx)
          sources (when (and owner (= 1 (count inputs)))
                    (remove #(= :nil (:t %)) (t/members env (first inputs))))
          [element & others] (distinct (map #(java-element-info % owner) sources))
          element-type (if (and (seq sources) (every? :java-element-value sources))
                         (apply t/union (map :java-element-value sources))
                         (when (and element (empty? others)) (java-element-type element (first element))))]
      (t/with-assumption
       (apply t/union
              (for [member (t/members env result)]
                (cond-> member
                  (= :coll (:t member)) (assoc :jvm-class class-name)
                  (and (= :coll (:t member)) element-type) (assoc :of element-type))))
       (t/assumption result)))))

(defn- core-unary-result [ctx node refine]
  (let [[inputs fallback] (core-call-result ctx node)]
    (if (and refine (= 1 (count inputs)))
      (refine-unary-result ctx (first inputs) fallback refine)
      fallback)))

(doseq [head '[qualified-keyword? simple-keyword? qualified-symbol? simple-symbol?
               qualified-ident? simple-ident? ident?]]
  (defmethod special head [ctx node _]
    (core-unary-result
     ctx node
     (fn [member]
       (let [[yes no] (guards/qualification-parts (:env ctx) (t/qualification-target head) member)]
         (cond (= t/never yes) (t/lit false)
               (= t/never no) (t/lit true)))))))
