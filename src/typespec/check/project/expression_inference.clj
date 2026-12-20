(in-ns 'typespec.check)

(defn- add-join-bounds [[lo hi] [lower upper]]
  [(+' lo lower) (when (and hi upper) (+' hi upper))])

(defn- scale-join-bounds [[lo hi] [width-lo width-hi]]
  [(*' lo width-lo)
   (cond
     (or (= 0 hi) (= 0 width-hi)) 0
     (and hi width-hi) (*' hi width-hi))])

(defn- joined-member-bounds [ctx source separator]
  (let [member (or (map-entry-sequence source) source)
        [lo hi] (sequence-member-bounds member)
        widths (if-let [items (or (:items member) (:java-list-items member))]
                 (reduce add-join-bounds [0 0] (map #(stringified-bounds ctx %) items))
                 (scale-join-bounds [lo hi] (stringified-bounds ctx (elem-type ctx member))))
        separators [(max 0 (dec' lo)) (when hi (max 0 (dec' hi)))]
        [lower upper] (add-join-bounds widths (scale-join-bounds separators separator))]
    [(if (:platform source) 0 lower) upper]))

(defmethod special 'clojure.string/join [ctx node _]
  (let [[inputs result] (core-call-result ctx node)
        argc (count inputs)
        source (peek inputs)
        env (:env ctx)]
    (if (and (#{1 2} argc) (= :string (:name result)) (not (length/constrained? result))
             (not (:guards-disabled? ctx))
             (proofs/stable-proof-var? env 'clojure.string/join)
             (proofs/stable-proof-var? env 'clojure.core/str)
             (= 'clojure.string/join (proofs/builtin-head ctx node))
             (every? #(and (empty? (:directives %)) (not (env/raw-tag-node %))) (:children node))
             (not-any? t/assumption inputs)
             (not= :mismatch (:status (t/sub-result env (eff ctx source) t/seqable-type))))
      (let [separator (if (= 2 argc) (stringified-bounds ctx (first inputs)) [0 0])]
        (t/with-assumption
         (apply t/union
                (for [member (t/members env (eff ctx source))
                      :let [[lower upper] (joined-member-bounds ctx member separator)]]
                  (if (> lower Integer/MAX_VALUE)
                    t/never
                    (length/with-bounds result lower (when upper (min upper Integer/MAX_VALUE))))))
         (t/assumption result)))
      result)))

(defn- literal-split-result [ctx node operation inputs result limit]
  (let [pattern (nth (:children node) 2 nil)
        text (single-member ctx (first inputs))
        lines? (= 'clojure.string/split-lines operation)]
    (when (and (= :lit (:t text)) (string? (:val text)) (<= (count (:val text)) 4096)
               (= :coll (:t result)) (= :vector (:kind result))
               (not (t/assumption result)) (not (some t/assumption inputs))
               (not (:guards-disabled? ctx))
               (proofs/stable-proof-var? (:env ctx) 'clojure.core/vec)
               (proofs/stable-collection-callable? ctx 'clojure.string/split)
               (or (not lines?) (proofs/stable-proof-var? (:env ctx) operation))
               (= operation (proofs/builtin-head ctx node))
               (every? #(and (empty? (:directives %)) (not (env/raw-tag-node %))) (:children node))
               ;; Never execute an arbitrary source regex during analysis.
               (or lines? (and (= :regex (:op pattern))
                               (or (#{"\\s+" "\\s" " +" "\\t+"} (:pattern pattern))
                                   (literal-regex-alternatives (:pattern pattern))))))
      (let [parts (if lines?
                    (str/split-lines (:val text))
                    (str/split (:val text) (Pattern/compile (:pattern pattern)) limit))
            size (count parts)]
        (if (<= size 64)
          (t/tuple (mapv t/lit parts) (:of result))
          (length/with-bounds result size size))))))

(defn- split-fields [result]
  ;; A zero limit discards trailing empty strings, possibly all fields.
  ;; Keep the evidence local to splits instead of changing arbitrary vectors.
  (if (and (= :coll (:t result)) (= :vector (:kind result)))
    (vary-meta result assoc ::split-fields true)
    result))

(defmethod special 'clojure.string/split-lines [ctx node operation]
  (let [[inputs result] (core-call-result ctx node)]
    (or (when (= 1 (count inputs)) (literal-split-result ctx node operation inputs result 0))
        (split-fields result))))

(defmethod special 'clojure.string/split [ctx node operation]
  (let [[inputs result] (core-call-result ctx node)
        {:keys [t val]} (when (= 3 (count inputs)) (single-member ctx (peek inputs)))
        limit (cond (= 2 (count inputs)) 0
                    (and (= :lit t) (number? val)) (checked-int-index val))]
    (cond
      (some? limit)
      (or (literal-split-result ctx node operation inputs result limit)
          (if (or (zero? limit) (not= :coll (:t result)))
            (split-fields result)
            (t/with-assumption (length/with-bounds result 1 (when (pos? limit) limit))
                               (or (t/assumption result) (t/assumption (peek inputs))))))
      (and (= :lit t) (number? val))
      (do (report! ctx (peek (args-of node)) "TSP2345"
                   (str "split limit cannot be represented as a JVM int: " (pr-str val)))
          t/never)
      :else (split-fields result))))

(defmethod special 'clojure.string/escape [ctx node _]
  (let [[text mapper :as args] (args-of node)]
    (if (not= 2 (count args))
      (second (core-call-result ctx node))
      (let [env (:env ctx)
            head (first (:children node))
            {:keys [type]} (read-var ctx (:val head) head :call)
            {[text-contract mapper-contract] :params result :ret} (first (:arities type))
            source (eff ctx (infer ctx text))
            characters? (and (not= t/never source)
                             (not (every? #{(t/lit "")} (t/members env source)))
                             (not= :mismatch (:status (t/sub-result env source text-contract))))
            inputs [(t/class-type "java.lang.Character")]
            callback-context (when (and characters? (callback-node? ctx mapper))
                               (direct-callback-context inputs false))
            callback (infer ctx mapper callback-context)]
        (assignable! ctx text source text-contract)
        (when characters?
          (assignable! ctx mapper callback mapper-contract)
          (call-typed-value ctx mapper mapper callback [mapper] inputs))
        (if (some #{t/never} [source callback]) t/never result)))))

(defn- string-transform-bounds [ctx source trim]
  (let [bounds (mapv (fn [member]
                       (let [value (:val member)]
                         (when (or (string? value) (#{:string "java.lang.String"} (:name member)))
                           (cond
                             (nil? trim) (sequence-member-bounds member)
                             (string? value) (let [size (count (trim value))] [size size])
                             :else [0 (second (length/bounds member))]))))
                     (t/read-members (:env ctx) (eff ctx source)))]
    (when (and (seq bounds) (every? some? bounds))
      [(apply min (map first bounds))
       (when (every? second bounds) (apply max (map second bounds)))])))

(doseq [[operation trim] {'clojure.string/reverse nil
                          'clojure.string/trim str/trim
                          'clojure.string/triml str/triml
                          'clojure.string/trimr str/trimr
                          'clojure.string/trim-newline str/trim-newline}]
  (defmethod special operation [ctx node _]
    (let [[[source :as inputs] result] (core-call-result ctx node)
          bounds (when (and (= 1 (count inputs)) (= :string (:name result))
                            (not (:guards-disabled? ctx)) (proofs/stable-proof-var? (:env ctx) operation))
                   (string-transform-bounds ctx source trim))]
      (if-let [[lower upper] bounds]
        (t/with-assumption (length/with-bounds result lower upper)
                           (or (t/assumption result) (t/assumption source)))
        result))))

(defn- check-macro-contract [ctx node head sym args contract]
  (case (:shape contract)
    (:malli-defn :malli-defmethod)
    (do (report! ctx head "TSP7031"
                 (str "macro " sym " does not match the supported top-level Malli declaration")
                 :severity :warning)
        t/unknown)
    :setting-accessors
    (do (report! ctx head "TSP7031"
                 (str "macro " sym " does not match the supported top-level setting declaration")
                 :severity :warning)
        t/unknown)
    :arglists-defn
    (do (report! ctx head "TSP610-02"
                 (str "macro " sym " expects a top-level function name and compatible parameter vectors"))
        t/unknown)
    ::forwarded-function
    (let [type (var-type ctx (:target contract))]
      (when *callables* (record-callable! ctx head (:target contract) type))
      (call-typed-value (non-tail ctx) node head type args nil))
    :expression-args (check-macro-expressions ctx node sym args contract)
    :deferred-body (check-deferred-body ctx node args contract)
    :named-function-body (check-named-function-body ctx node args contract)
    :methodical-defmethod (check-methodical-body ctx node args)
    :vector-comprehension (check-vector-comprehension ctx node sym args)
    :lint-as
    (if (macros/lint-as-shape? (:target contract) args)
      (do (when coverage/*state* (coverage/trusted! ctx :lint-as))
          (special ctx node (:target contract)))
      (do (coverage/uncovered! ctx node :unsupported-macro-shape)
          (report! ctx head "TSP610-02"
                   (str "macro " sym " does not match the shape of " (:target contract))
                   :reasons #{:unsupported-macro-shape}
                   :related [{:file (:origin contract)
                              :pos {:row 1 :col 1 :end-row 1 :end-col 1}
                              :message "lint-as declaration"}])
          (t/unknown-from :unsupported-macro)))
    :malli-defendpoint (check-endpoint-body ctx head args contract)
    :malli-fn (check-malli-function ctx node args contract)
    (:literal-codepoint :codepoint-case) (check-codepoint-macro ctx node args contract)
    (check-macro-body ctx node args contract)))

(defn- infer-list [ctx node]
  (let [h (first (:children node))
        args (args-of node)
        file (:file ctx)]
    (when (and (#{:sym :kw} (:op h))
               (some literal-directive? (:directives h)))
      (infer ctx h))
    (cond
      (::macros/malli-schema-declaration node) t/unknown
      (nil? h) {:t :coll :kind :seq :of t/never :jvm-class "clojure.lang.PersistentList$EmptyList"}
      (= :kw (:op h))
      (let [[source default :as inputs] (mapv #(infer ctx %) args)]
        (cond
          (not (#{1 2} (count inputs))) (apply-arity! ctx node (parse/unparse h) [1 2] (count inputs))
          (some #(= :never (:t %)) inputs) t/never
          (invalid-sorted-probe? ctx (parse/unparse h) source h (t/lit (:val h))) t/never
          default (explain-lookup-default ctx default (read-key ctx source (:val h) h default t/unknown))
          (= node (::tag-read ctx))
          (let [{:keys [type optional?]} (literal-path-step ctx (eff ctx source) h (:val h))]
            (t/with-assumption (if optional? (t/union type t/nil-t) type) (t/assumption source)))
          :else (let [result (read-key ctx source (:val h) h)]
                  (if (and (= :map (:t source)) (contains? (:req source) (:val h)))
                    (explain-nullable-lookup ctx h result (constantly true))
                    result))))
      (not= :sym (:op h))
      (let [partial-callback? (inline-partial-callback? ctx h)
            types (when (or partial-callback? (inline-callback? ctx h)) (mapv #(infer ctx %) args))
            inferred (if partial-callback?
                       (infer (assoc ctx ::partial-invocation [h types]) h)
                       (infer ctx h (some-> types direct-callback-context)))
            ft (t/resolve-t (:env ctx) (eff ctx inferred))]
        (call-typed-value ctx node h ft args types))
      (contains? (:locals ctx) (:val h))
      (do
        (when (or *definitions* *reference-sites*) (record-local-navigation! ctx h))
        (if-let [callback (deferred-callback ctx h)]
          (let [types (mapv #(infer ctx %) args)]
            (if (some #{t/never} types)
              t/never
              (let [ft (force-callback ctx callback (direct-callback-context types (not (:partial-callback? callback))))]
                (when *callables* (record-callable! ctx h (:val h) ft))
                (apply-type ctx ft types node (str (:val h))))))
          (let [type (get-in ctx [:locals (:val h)])]
            (when *callables* (record-callable! ctx h (:val h) type))
            (call-typed-value ctx node h type args nil))))
      :else
      (let [sym (:val h) n (name sym) env (:env ctx)
            resolved (env/resolve-sym file sym)
            source-head (env/resolved-head sym resolved)
            own? (and (nil? (namespace resolved))
                      (contains? (get (:ns-defs env) (:ns file)) source-head))
            head (or (when-not own? (t/core-name file sym)) source-head)
            core-sym (if (namespace head) head (symbol "clojure.core" (name head)))
            extern? (= :extern (:source (get (:vars env) core-sym)))
            rule (when (and (not own?) (not extern?))
                   (if *parallel-special-dispatch*
                     (special-rule head)
                     (when (not= (get-method special head) (get-method special ::none))
                       special)))
            ;; An unqualified, unreferred head names a contract only when this
            ;; namespace itself defines that macro: never a function or core form.
            macros (:macros env)
            contract-sym (if (namespace resolved)
                           resolved
                           (when (pos? (count macros))
                             (let [local-sym (symbol (str (:ns file)) (name source-head))]
                               (when (contains? macros local-sym) local-sym))))
            origin (when contract-sym (get (:var-imports env) contract-sym))
            macro-contracts (:macro-contracts env)
            contract (or (get macro-contracts contract-sym)
                         (when origin
                           (let [original (get macro-contracts origin)]
                             (when (#{:binding-body :expression-args :deferred-body :named-function-body
                                      :malli-fn :literal-codepoint :codepoint-case :methodical-defmethod} (:shape original)) original)))
                         (when-let [forwarder (get (:expression-argument-forwarders env) (or origin contract-sym))]
                           (forwarded-expression-contract ctx (or origin contract-sym) forwarder (count args))))
            spec-contract (when-not (:guards-disabled? ctx)
                            (let [contracts (:spec-macro-contracts env)]
                              (or (get contracts contract-sym) (when origin (get contracts origin)))))
            let-result-macros (:let-result-macros env)
            let-result-binding (or (get let-result-macros contract-sym)
                                   (when origin (get let-result-macros origin)))
            constructor (source-constructor env contract-sym)
            body-function-macros (:body-function-macros env)
            body-function (or (get body-function-macros contract-sym)
                              (when origin (get body-function-macros origin)))
            try-nil-macro (get-in env [:try-nil-macros (or origin contract-sym)])
            import-forwarder (get (:import-forwarders env) contract-sym)
            _ (when (and (::transitive-strict (:opts ctx)) (not own?)
                         (#{'eval 'load 'load-file 'load-string 'require 'use 'alias 'refer 'requiring-resolve 'resolve 'ns-resolve}
                          (t/core-name file sym))
                         (not (contains? (::parse/literal-loader-sites file) (:pos node))))
                (report! ctx h "TSP730-03" (str "strict scope cannot resolve the dependencies of " sym)))
            r (if contract
                (check-macro-contract ctx node h sym args contract)
                (cond
                    (and rule (env/sequence-shape-vars core-sym)
                         (not (proofs/stable-collection-callable? ctx core-sym)))
                    (if (some #{t/never} (mapv #(infer ctx %) args)) t/never t/unknown)
                    rule (do (when (and *callables* (selected-editor-node? ctx h) (not (core/stdlib-macro? core-sym)))
                               (record-callable! ctx h core-sym (builtin-var-type ctx core-sym)))
                             (rule ctx node head))
                    import-forwarder
                    (if-let [operator (env/import-forwarder-head import-forwarder node)]
                      (special ctx node operator)
                      (do (report! ctx h "TSP2554" (str sym " is called with " (count args) " argument(s)"))
                          t/unknown))
                    spec-contract (check-spec-macro ctx node contract-sym spec-contract args)
                    let-result-binding (check-let-result-macro ctx node let-result-binding args)
                    constructor (check-constructor-macro ctx node constructor args)
                    body-function (check-body-function-macro ctx node body-function args)
                    (and try-nil-macro (not (:guards-disabled? ctx))
                         (proofs/stable-collection-callable? ctx contract-sym)
                         (or (not origin) (proofs/stable-collection-callable? ctx origin)))
                    (check-try-nil-macro ctx node try-nil-macro args)
                    ;; a macro of Clojure itself without a rule yet: its body is not checked
                    (and (not own?) (not extern?) (core/stdlib-macro? core-sym))
                    (do (coverage/uncovered! ctx node :skipped-macro)
                        (unknown-at ctx h (t/unknown-from :unsupported-macro) :unsupported-macro core-sym))
                    :else ::none))
            cname (when (= ::none r) (java-static? ctx sym))
            constructor-sym (when (= ::none r) (dotted-constructor-symbol sym))]
        (cond
          (not= ::none r) r
          (and (nil? (namespace sym)) (str/starts-with? n ".-")) (instance-field-call ctx node (subs n 2))
          (and (nil? (namespace sym)) (str/starts-with? n ".") (> (count n) 1) (not= ".." n))
          (let [[target & arg-nodes] args]
            (method-call ctx node target h (subs n 1) arg-nodes :no-zero-arg-method))
          constructor-sym
          (constructor-call ctx node (t/resolve-class (:imports file) constructor-sym) args)
          cname (if (and (> (count n) 1) (str/starts-with? n "."))
                  (qualified-instance-call ctx node h cname args)
                  (java-call ctx node h cname n true args :no-methods
                             {:tags (java-parameter-tags h)}))
          (source-macro? env file resolved macros)
          (let [macro-sym (or contract-sym resolved)]
            (report! ctx h "TSP7031" (str "macro " sym " is not described: its body is not checked")
                     :severity :warning :skipped-macro (str macro-sym))
            (coverage/uncovered! ctx node :skipped-macro)
            (unknown-at ctx h (t/unknown-from :unsupported-macro) :unsupported-macro macro-sym))
          :else
          (let [{full :sym :keys [type known-ns? private?]} (read-var ctx sym h :call resolved)
                ctx (cond-> ctx
                      (and (::lazy-probe ctx) full (not= "clojure.core" (namespace full)))
                      (assoc ::probe-args args))]
            (if type
              (do (when *callables* (record-callable! ctx h full type))
                  (call-typed-value ctx node h type args nil))
              (let [reason (cond known-ns? :missing-contract
                                 (qualified-symbol? resolved) :missing-extern
                                 (= (namespace full) (str (:ns file))) :unresolved-call
                                 :else :missing-contract)
                    result (t/unknown-from reason)
                    located (or (when-not private?
                                  (or (untyped-dynamic-var ctx full result)
                                      (untyped-source-var ctx full result)))
                                (unknown-at ctx h result reason (if (qualified-symbol? resolved) full sym)))]
                (when (and (= :missing-extern reason)
                           (#{:warning :error} (get-in ctx [:opts :levels 'TSP711-02])))
                  (report! ctx h "TSP711-02" (str "no external declaration for " full)
                           :severity :warning :reasons #{reason}))
                (check-unknown-call ctx args located)))))))))

(defn- literal-element-type [ctx types]
  (apply t/union (if (:preserve-literals? ctx) types (map widen types))))

(defn- computed-map-literal [ctx pairs static-keys types]
  (let [env (:env ctx)
        entries (mapv (fn [[_ vnode] literal-key [key-type value-type]]
                        (let [key-type (t/resolve-t env (eff ctx key-type))
                              key (if (some? literal-key) literal-key (map-lookup-key key-type))]
                          {:key key
                           :known? (or (some? key) (= :nil (:t key-type)))
                           :key-type key-type
                           :value-type (stored-value (check-key-value! ctx key vnode value-type))}))
                      pairs static-keys (partition 2 types))
        known (filterv :known? entries)
        dynamic (remove :known? entries)
        shape (assoc empty-map-shape :fresh true
                     :map-storage (if (<= (count pairs) t/array-map-max-entries) :array :hash)
                     :req (into (array-map) (map (juxt :key :value-type)) known))
        index (when (and (seq dynamic) (every? #(not (#{:unknown :any} (get-in % [:key-type :t]))) dynamic))
                {:t :map-of :k (apply t/union (map :key-type dynamic))
                 :v (apply t/union (map :value-type dynamic))})
        result (cond
                 (or (some #{t/never} types)
                     (and (next known) (not (apply distinct? (map :key known))))) t/never
                 (empty? dynamic) shape
                 (and index (seq known)) (assoc shape :complete-keys? false :map-index index)
                 index (length/with-bounds index (count entries) (count entries))
                 :else (t/prim :map))]
    (t/with-assumption result (some t/assumption types))))

(defn- untyped-core-function-value [ctx node resolved]
  (when (= "clojure.core" (namespace resolved))
    (let [head (symbol (name resolved))]
      (when (and (contains? (core/stdlib-publics 'clojure.core) head)
                 (not (core/stdlib-macro? resolved))
                 (not= (get-method special head) (get-method special ::none)))
        (unknown-at ctx node t/unknown :missing-core-function-signature resolved)))))

(defn- untyped-value-read [ctx node resolved]
  (let [written (:val node)
        file (:file ctx)]
    (cond
      (and (qualified-symbol? resolved)
           (or (qualified-symbol? written) (contains? (:refers file) written))
           (let [ns-sym (symbol (namespace resolved))]
             (and (not= ns-sym (:ns file)) (not (known-ns? ctx ns-sym)))))
      (unknown-at ctx node t/unknown :missing-extern-var resolved)

      ;; An unqualified name defaults to clojure.core even when no such
      ;; Var exists. A macro may introduce a binding we cannot see.
      (and (simple-symbol? written) (not (contains? (:refers file) written))
           (not (special-symbol? written))
           (not (contains? (get-in ctx [:env :ns-defs (:ns file)]) written))
           (case (namespace resolved)
             "clojure.core" (not (contains? (core/stdlib-publics 'clojure.core) (symbol (name resolved))))
             (= (namespace resolved) (str (:ns file)))))
      (unknown-at ctx node t/unknown :unresolved-value written)

      :else t/unknown)))

(defn- infer* [ctx node]
  (case (:op node)
    :str (t/lit (:val node))
    :char (t/character-literal (:val node))
    :uuid (t/prim :uuid)
    :num (t/lit (:val node))
    :kw (t/lit (:val node))
    :bool (t/lit (:val node))
    :nil t/nil-t
    :opaque (t/unknown-from :unsupported-reader-form)
    :var (var-reference ctx (:children node))
    :regex (regex-literal-type node)
    :sym (let [s (:val node)
               cname (java-static? ctx s)
               class-name (class-symbol-name ctx node)]
           (cond (contains? (:locals ctx) s) (local-type ctx s)
                 class-name (class-object-type class-name)
                 cname (let [{:keys [field reason]} (java/field-contract cname (name s) true)]
                         (when reason (unavailable-java-contract! ctx node cname reason))
                         (cond field (java-field-type field)
                               reason (unknown-at ctx node (t/unknown-from :unresolved-java) :unresolved-java cname)
                               :else t/unknown))
                 :else (let [{:keys [sym type private?]} (read-var ctx s node :value)
                             entry (get (:vars (:env ctx)) sym)]
                         (cond-> (or type
                                     (untyped-core-function-value ctx node sym)
                                     (when-not private?
                                       (or (untyped-dynamic-var ctx sym t/unknown)
                                           (untyped-source-var ctx sym t/unknown)))
                                     (untyped-value-read ctx node sym))
                           (and (= :fn (:t type)) (nil? entry) (= "clojure.core" (namespace sym))
                                (not (:guards-disabled? ctx)) (proofs/stable-proof-var? (:env ctx) sym))
                           (vary-meta assoc ::t/core-function true ::t/fn-instance
                                      (not (contains? '#{clojure.core/print-method clojure.core/print-dup
                                                         clojure.core/in-ns clojure.core/load-file} sym)))
                           (and (= :fn (:t type)) (:parts entry)
                                (= 1 (get (:root-definitions (:env ctx)) sym))
                                (not (dynamic-definition? entry)))
                           (vary-meta assoc ::t/native-closure true)))))
    :vector (let [items (mapv #(stored-value (infer ctx %)) (:children node))]
              (if (some #{t/never} items)
                t/never
                (cond-> (t/tuple items (literal-element-type ctx items))
                  (compiler-vector-class ctx node) (assoc :jvm-class "clojure.lang.PersistentVector"))))
    :set (let [items (:children node)
               types (mapv #(infer ctx %) items)
               elements (if (every? finite-value? types)
                          (apply t/union types)
                          (literal-element-type ctx types))
               size (count items)
               minimum (if (every? literal-node? items)
                         (count (set (map :val items)))
                         (if (zero? size) 0 1))]
           (if (some #{t/never} types)
             t/never
             (length/with-bounds {:t :coll :kind :set :of elements :jvm-class "clojure.lang.PersistentHashSet"} minimum size)))
    :map (let [children (:children node)
               pairs (partition 2 children)
               static-keys (map map-literal-key (map first pairs))]
           (when (:missing-directive-target (peek children))
             (literal-directives ctx (peek children)))
           (if (every? some? static-keys)
             (let [fields (mapv (fn [[k v] kk]
                                  (let [_ (when (some literal-directive? (:directives k)) (infer ctx k))
                                        vty (check-key-value! ctx kk v (infer ctx v))]
                                    (when (and (qualified-keyword? kk) (not (get-in (:env ctx) [:specs kk]))
                                               (contains? (:key-nss (:env ctx)) (namespace kk))
                                               (or (:strict (:opts ctx)) (suggestions/similar kk (keys (:specs (:env ctx))))))
                                      (report! ctx k "TSP2304" (str "no spec for " kk (suggestions/hint-suffix kk (keys (:specs (:env ctx)))))))
                                    [kk (stored-value vty)]))
                                pairs static-keys)]
               (if (some #{t/never} (map second fields))
                 t/never
                 {:t :map :fresh true :inferred true :complete-keys? true :opt {}
                  :map-storage (if (<= (count fields) t/array-map-max-entries) :array :hash)
                  :req (into (array-map) fields)}))
             (computed-map-literal ctx pairs static-keys (mapv #(infer ctx %) children))))
    :quote (quoted-data-type ctx (first (:children node)))
    :fn-lit (infer-callback ctx node nil)
    :list (let [result (infer-list ctx node)]
            (if (and (::non-nil-positions ctx)
                     (contains? (::non-nil-positions ctx) (vector-read-key ctx node)))
              (t/remove-nil (:env ctx) result)
              result))
    t/unknown))

(defn- infer-expression [ctx node callback-arity]
  (when (or *definitions* *reference-sites*) (record-local-navigation! ctx node))
  (let [dirs (seq (:directives node))
        literal-dirs (when dirs (literal-directives ctx node))
        satisfies (get literal-dirs 't/satisfies)
        before-trust (when satisfies @*trust*)
        ctx (if (and (#{:map :vector :set} (:op node))
                     (or (:preserve-literals? ctx) (get literal-dirs 't/const)))
              (assoc ctx :preserve-literals? true)
              (dissoc ctx :preserve-literals?))
        ty (if-let [callback (deferred-callback ctx node)]
             (force-callback ctx callback callback-arity)
             (if callback-arity (infer-callback ctx node callback-arity) (infer* ctx node)))
        ty (if (seq (:meta node))
             (if-let [h (check-hint! ctx node ty "type of the expression" :expression)]
               (if (or (= :sym (:op node)) (constructor-form-class ctx node))
                 ty
                 (hinted-expression-type (:env ctx) ty h))
               ty)
             ty)
        ty (if-let [cast (when dirs (some #(when (= 't/cast (directive-head %)) %) dirs))]
             (do (when coverage/*state* (coverage/original-type! ctx node ty))
                 (record-escape! ctx cast :cast)
                 (let [requested (parse-directive-type ctx cast)]
                   (cond
                     (= :never (:t ty)) ty
                     (never-type? (:env ctx) requested)
                     (do (report! ctx cast "TSP2322" "a cast cannot establish that this expression never returns")
                         ty)
                     :else (t/with-assumption requested :cast))))
             (if-let [any (when dirs (some #(when (= 't/any (directive-head %)) %) dirs))]
               (do (when coverage/*state* (coverage/original-type! ctx node ty))
                   (record-escape! ctx any :any)
                   (if (= :never (:t ty)) ty (t/with-assumption t/any :any)))
               ty))]
    (when satisfies (check-satisfies! ctx node satisfies ty before-trust))
    (record! ctx node ty)))

(defn infer
  ([ctx node] (infer ctx node nil))
  ([ctx node callback-arity]
   (let [owner (when coverage/*state* (coverage/source-key ctx node))]
     (if owner
       (binding [coverage/*owner* owner] (infer-expression ctx node callback-arity))
       (infer-expression ctx node callback-arity)))))
