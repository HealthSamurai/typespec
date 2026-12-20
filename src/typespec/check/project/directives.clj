(in-ns 'typespec.check)

;; ---- infer ----

(defn- parse-directive-type [ctx d]
  (let [form (parse/node->data (second (:children d)))]
    (t/parse-type (env/type-ctx (:file ctx) (fn [f] (report! ctx d "TSP9001" (str "not a type: " (pr-str f))))) form)))

(defn- directive-head [directive]
  (:val (first (:children directive))))

(def ^:private literal-directive? (comp '#{t/const t/satisfies} directive-head))

(defn- literal-directives [ctx node]
  (when-let [directives (seq (filter literal-directive? (:directives node)))]
    (let [groups (group-by directive-head directives)
          conflict (or (some #(#{'t/cast 't/any} (directive-head %)) (:directives node))
                       (env/tag-node node))]
      (into {}
            (keep (fn [d]
                    (let [h (directive-head d)]
                      (if-let [message (cond
                                         (:missing-directive-target node) "missing expression"
                                         (next (groups h)) "duplicate directive on one expression"
                                         conflict "cannot combine with t/cast, t/any or a type hint on the same expression"
                                         (not= (count (:children d)) (if (= h 't/const) 1 2))
                                         (if (= h 't/const) "expects no arguments" "expects exactly one type"))]
                        (do (report! ctx d "TSP280-02" (str h ": " message)) nil)
                        [h d]))))
            directives))))

(defn- record-escape! [ctx directive kind]
  ;; t/satisfies tracks visits within the expression. The trust summary counts source directives.
  (let [site [(:file (:file ctx)) (:pos directive)]]
    (swap! *trust* (fn [trust]
                    (cond-> (update trust kind inc)
                      (not (:quiet ctx)) (update-in [::escape-sites kind] (fnil conj #{}) site))))))

(defn- check-satisfies! [ctx node directive actual before-trust]
  (let [annotation (second (:children directive))
        env (:env ctx)
        {:keys [type reason]} (literals/parse-contract env (:file ctx) (parse/node->data annotation true))
        escape (some #(when (> (get @*trust* % 0) (get before-trust % 0)) %) [:cast :any])]
    (if reason
      (report! ctx annotation "TSP280-01" (str "t/satisfies cannot check " (parse/unparse annotation)
                                             " (" (name reason) ")")
               :reasons #{reason})
      (if-let [issue (or escape (literals/evidence-issue env actual))]
        (report! ctx node "TSP280-01" (str "t/satisfies cannot establish " (show-ref ctx type)
                                         " (" (name issue) ")")
                 :reasons #{issue})
        (let [fields (when (= :map (:op node))
                       (into {} (map (fn [[k v]] [(:val k) {:key k :value v}]))
                             (partition 2 (:children node))))]
          (binding [t/*strict-shapes* true]
            (doseq [[code message details [role field]] (problems ctx node actual type)]
              (apply report! ctx (or (get-in fields [field role]) node) code message
                     (mapcat identity (cond-> details (= "TSP210-01" code) (assoc :severity :error)))))))))))

(defn- check-macro-body [ctx node args contract]
  (if-let [{:keys [leading patterns options body]} (macros/binding-body-invocation args contract)]
    (let [ctx (dissoc ctx :load-time? :recur-target)]
      (when coverage/*state* (coverage/trusted! ctx :macro-contract))
      (doseq [[expression expected] (concat (map vector leading (:leading contract))
                                            (map vector options (:options contract)))]
        (assignable! ctx expression (infer ctx expression) expected))
      (let [body-ctx (reduce (fn [c [pattern type]]
                               (record! ctx pattern type)
                               (bind-pattern c pattern type))
                             ctx (map vector patterns (:bindings contract)))
            actual (infer-body body-ctx body)]
        (check-return! body-ctx (or (last body) node) actual (:ret contract))))
    (report! ctx node "TSP7032"
             (if (some #(contains? contract %) [:leading :options :min-bindings :destructure?])
               "macro arguments do not match the binding-body contract; body not checked"
               "macro contract requires a first-argument vector of distinct simple symbols matching :bindings; body not checked")))
  ;; The body contract describes checks inside the macro, not its expression type.
  t/unknown)

(defn- check-methodical-body [ctx node args]
  (if-let [{:keys [target dispatch unique-key qualifier bodies]} (macros/methodical-method args)]
    (let [body-ctx (cond-> (dissoc ctx :load-time? :recur-target)
                     (contains? #{nil :around} qualifier) (bind 'next-method t/unknown))]
      (when coverage/*state* (coverage/trusted! ctx :macro-contract))
      (when (qualified-ident? (:val unique-key))
        (report! ctx unique-key "TSP7032" "a qualified Methodical auxiliary key would generate an invalid function name"))
      (when-let [name (qualified-var (:file ctx) (:val target))]
        (record-var-use! ctx name target :implementation))
      (infer ctx dispatch)
      (when unique-key (infer ctx unique-key))
      (doseq [[params & body] bodies]
        (let [{:keys [fixed rest]} (env/split-params params)
              clause (reduce (fn [c param]
                               (bind-pattern c param (untyped-parameter c param t/unknown)))
                             body-ctx fixed)
              clause (if rest
                       (bind-pattern clause rest (if (= :map (:op rest))
                                                   t/unknown
                                                   (untyped-method-tail clause rest)))
                       clause)]
          (infer-body clause body))))
    (report! ctx node "TSP7032"
             "macro arguments do not match a supported Methodical method declaration; body not checked"))
  t/unknown)

(defn- source-malli-context [ctx]
  (let [file (:file ctx)]
    (macros/malli-type-context (assoc file :defined-symbols (get-in ctx [:env :ns-defs (:ns file)])
                                          :locals (set (keys (:locals ctx)))))))

(defn- check-named-function-body [ctx node args contract]
  (let [context (when (:read-schemas? contract) (source-malli-context ctx))
        registry (get-in ctx [:env :malli-registries (:registry-def contract)])]
    (if-let [{:keys [options function]} (macros/named-function-body context contract registry args)]
      (do
        (when coverage/*state* (coverage/trusted! ctx :macro-contract))
        (run! #(infer ctx %) options)
        (infer-fn ctx (assoc node :children function :synthetic true) nil))
      (report! ctx node "TSP7032" "macro contract requires a name followed by function parameter vectors and bodies")))
  t/unknown)

(defn- check-codepoint-macro [ctx node args {:keys [shape label-groups]}]
  (if (= :literal-codepoint shape)
    (if-let [value (when (= 1 (count args)) (macros/literal-codepoint (first args)))]
      (do (when coverage/*state* (coverage/trusted! ctx :macro-contract))
          (infer ctx value))
      (do (report! ctx node "TSP7032" "macro contract requires one character or int literal")
          t/unknown))
    (if-let [arguments (macros/codepoint-case-arguments args label-groups)]
      (do (when coverage/*state* (coverage/trusted! ctx :macro-contract))
          (special ctx (update node :children #(into [(first %)] arguments)) 'case))
      (do (report! ctx node "TSP7032" "macro contract requires a test and distinct codepoint case labels")
          t/unknown))))

(defn- check-deferred-body [ctx node args {:keys [ret loop?]}]
  (if (and loop? (not (macros/lint-as-shape? 'loop args)))
    (do (report! ctx node "TSP7032" "macro contract requires a vector of loop binding pairs")
        t/unknown)
    (let [body-ctx (dissoc ctx :load-time? :recur-target ::form-continuation ::expected-npe)]
      (when coverage/*state* (coverage/trusted! ctx :macro-contract))
      (if loop?
        (special body-ctx node 'loop)
        (infer-body body-ctx args))
      (or ret t/unknown))))

(defn- leading-throwable? [ctx ty]
  (when (and ty (not (t/assumption ty)))
    (let [members (t/members (assoc (:env ctx) :strict-nil true) ty)]
      (and (seq members)
           (every? (fn [member]
                     (when (= :class (:t member))
                       (when-let [cls (t/load-class (:name member))]
                         (.isAssignableFrom Throwable cls))))
                   members)))))

(defn- check-macro-expressions [ctx node sym args {:keys [sig ret evaluation format]}]
  (when coverage/*state* (coverage/trusted! ctx :macro-contract))
  (let [ctx (dissoc ctx :load-time? :recur-target)
        active (cond
                 sig (call-fn ctx node (str sym) sig args)
                 format
                 (let [types (mapv #(infer ctx %) args)
                       start (:index format)
                       cause? (and (:throwable-first? format)
                                   (leading-throwable? ctx (get types start)))
                       index (if cause? (inc start) start)]
                   (if (some #(= :never (:t %)) types)
                     t/never
                     (do
                       (when (and (< index (count args))
                                  (not (and (not cause?) (:literal-message? format)
                                            (= index (dec (count args)))
                                            (= :str (:op (nth args index))))))
                         (checked-format-result ctx node (subvec (vec args) index)
                                                (subvec types index) (t/prim :string)))
                       (or ret t/unknown))))
                 evaluation (let [types (mapv #(infer ctx %) args)]
                              (if (some #(= :never (:t %)) types) t/never (or ret t/unknown)))
                 :else (do (run! #(infer ctx %) args) (or ret t/unknown)))]
    (if (= :conditional evaluation)
      (t/union active t/nil-t)
      active)))

(defn- check-vector-comprehension [ctx node sym [bindings & body]]
  (if (macros/vector-comprehension-bindings? bindings)
    (do
      (when coverage/*state* (coverage/trusted! ctx :macro-contract))
      (let [{body-ctx :ctx :keys [lower upper assumption no-normal-exit?] :or {lower 0 upper 0}}
            (bind-seq-pairs (dissoc ctx :load-time? :recur-target) sym bindings true)
            item (if body-ctx (widen (dissoc (infer-body body-ctx body) :fresh)) t/never)]
        (if (or no-normal-exit? (and (= t/never item) (pos? lower)))
          t/never
          (let [empty? (or (= t/never item) (= 0 upper))]
            (t/with-assumption
             (length/with-bounds {:t :coll :kind :vector :of (if empty? t/never item)
                                  :jvm-class "clojure.lang.IPersistentVector"}
                                 (if empty? 0 lower) (if empty? 0 upper))
             assumption)))))
    (do (report! ctx (or bindings node) "TSP7032"
                 "macro contract requires a vector of comprehension bindings with :let, :when, or :while modifiers")
        t/unknown)))

(defn- check-malli-function [ctx node args contract]
  (let [context (when (:read-schemas? contract) (source-malli-context ctx))
        registry (get-in ctx [:env :malli-registries (:registry-def contract)])]
    (if-let [body (macros/malli-function-body context contract registry args)]
      (do (when coverage/*state* (coverage/trusted! ctx :macro-contract))
          (infer-fn ctx (assoc node :children body :synthetic true) nil))
      (do (report! ctx node "TSP7032" "macro contract requires an optional name and Malli function parameter vectors")
          t/unknown))))

(defn- check-endpoint-body [ctx head args contract]
  (let [context (source-malli-context ctx)
        registry (get-in ctx [:env :malli-registries (:registry-def contract)])]
    (if-let [{:keys [params body return-type]} (macros/endpoint-body context contract registry args)]
      (let [body-ctx (reduce (fn [c {:keys [binding type]}]
                               (let [input (untyped-parameter c binding type)]
                                 (record! c binding input)
                                 (bind-pattern c binding input)))
                             (dissoc ctx :load-time? :recur-target) params)
            actual (infer-body body-ctx body return-type)]
        (when return-type
          (check-return! body-ctx (or (last body) head) actual return-type "Malli endpoint response")))
      (report! ctx head "TSP7031"
               (str "macro " (:val head) " does not match the supported Malli endpoint")
               :severity :warning)))
  t/unknown)

(defn- forwarded-expression-contract [ctx macro-sym forwarder argc]
  (let [env (:env ctx)]
    (loop [{:keys [target arity variadic? prefix direct-call?]} forwarder, argc argc, offset 0,
           unchanged? true, direct? (and (not (:guards-disabled? ctx))
                                        (proofs/stable-collection-callable? ctx macro-sym)), seen #{}]
      (when (and target (not (contains? seen target))
                 (if variadic? (<= arity argc) (= arity argc)))
        (let [origin (get-in env [:var-imports target])
              resolved (or origin target)
              contract (or (get-in env [:macro-contracts target]) (get-in env [:macro-contracts origin]))
              unchanged? (and unchanged? (zero? prefix))
              direct? (and direct? direct-call? (proofs/stable-collection-callable? ctx target)
                           (or (not origin) (proofs/stable-collection-callable? ctx origin)))]
          (cond
            contract
            (when (and (= :expression-args (:shape contract)) (or unchanged? (not (:sig contract))))
              (if-let [index (get-in contract [:format :index])]
                (let [added (+ offset prefix)]
                  ;; A fixed prefix may itself contain the template. Only
                  ;; check a template supplied at this call site.
                  (if (< index added)
                    (dissoc contract :format)
                    (assoc-in contract [:format :index] (- index added))))
                contract))

            (and direct? (get-in env [:vars resolved :parts])
                 (not (get-in env [:vars resolved :private?]))
                 (= 1 (get-in env [:root-definitions resolved]))
                 (not (contains? (:macros env) resolved)))
            {:shape ::forwarded-function :target resolved}

            :else
            (recur (get-in env [:expression-argument-forwarders resolved])
                   (+ argc prefix) (+ offset prefix) unchanged? direct? (conj seen target))))))))

(defn- check-spec-macro [ctx node sym {:keys [spec index arity]} args]
  (if (= arity (count args))
    (doseq [[i arg] (map-indexed vector args)]
      (let [actual (infer ctx arg)]
        (when (= i index)
          (assignable! ctx arg actual (t/ref-t spec)))))
    (report! ctx node "TSP2554" (str sym " expects " arity " argument(s), got " (count args))))
  t/unknown)

(defn- check-let-result-macro [ctx node binder [initial & body]]
  (if initial
    (let [binding {:op :sym :val binder :synthetic true}
          expansion {:op :list
                     :children (into [{:op :sym :val 'clojure.core/let :synthetic true}
                                      {:op :vector :children [binding initial] :synthetic true}]
                                     (concat body [binding]))}]
      (special (dissoc ctx :recur-target) expansion 'let))
    (do (report! ctx node "TSP2554" (str (parse/unparse (first (:children node))) " expects at least one argument"))
        t/unknown)))

(defn- check-constructor-macro [ctx node {:keys [arity variadic? arguments class]} args]
  (let [arity-ok? (if variadic? (<= arity (count args)) (= arity (count args)))]
    (if arity-ok?
      (let [synthetic (assoc (select-keys node [:pos]) :synthetic true)
            forwarded (mapv (fn [[kind value]]
                              (case kind
                                :parameter (nth args value)
                                :rest-vector (assoc synthetic :op :vector :children (subvec args arity))
                                :literal (merge value synthetic)))
                            arguments)]
        (constructor-call ctx node class forwarded))
      (do (report! ctx node "TSP2554"
                   (str (parse/unparse (first (:children node))) " expects " (when variadic? "at least ")
                        arity " argument(s), got " (count args)))
          t/unknown))))

(defn- macro-argument-node [args [index position]]
  (let [source (nth args index)]
    (if (some? position)
      (when (#{:vector :list} (:op source))
        (or (get (:children source) position)
            {:op :nil :pos (:pos source) :synthetic true}))
      source)))

(defn- macro-callback-binding? [node]
  (or (#{:vector :map} (:op node))
      (and (= :sym (:op node)) (simple-symbol? (:val node)) (not= '& (:val node)))))

(defn- check-body-function-macro [ctx node {:keys [target arity argument-paths binding-paths]} args]
  (if (<= arity (count args))
    (let [argument-nodes (mapv (partial macro-argument-node args) argument-paths)
          bindings (mapv (partial macro-argument-node args) binding-paths)
          synthetic {:op :list :synthetic true :pos (:pos node)}
          callback (assoc synthetic :children (into [{:op :sym :val 'clojure.core/fn}
                                                      {:op :vector :children bindings}]
                                                     (drop arity args)))
          callee {:op :sym :val target :pos (:pos (first (:children node))) :synthetic true}]
      (if (and (every? some? argument-nodes) (every? macro-callback-binding? bindings))
        (infer ctx (assoc synthetic :children (conj (into [callee] argument-nodes) callback)))
        (do (report! ctx node "TSP7032" "macro arguments do not supply the expected callback bindings")
            t/unknown)))
    (do (report! ctx node "TSP2554"
                 (str (parse/unparse (first (:children node))) " expects at least " arity " argument(s)"))
        t/unknown)))

(defn- check-try-nil-macro [ctx node exception args]
  (let [handler {:op :list :synthetic true
                 :children [{:op :sym :val 'catch}
                            {:op :sym :val (symbol exception)}
                            {:op :sym :val (gensym "exception__")}
                            {:op :nil}]}]
    (special ctx (assoc node :children (conj (into [{:op :sym :val 'try}] args) handler)) 'try)))

(defn- check-unknown-call [ctx args result]
  (let [binding-vector (first args)
        bindings (:children binding-vector)
        possible? (and (= :vector (:op binding-vector)) (seq bindings)
                       (every? #(and (= :sym (:op %)) (simple-symbol? (:val %))) bindings))
        ;; An unresolved call may be a macro that introduces locals or a loop.
        ctx (cond-> (dissoc ctx :recur-target)
              possible? (update :possible-bindings (fnil into #{}) (map :val bindings)))]
    (run! #(infer ctx %) args)
    result))

(defn- call-typed-value [ctx node target type args arg-types]
  (let [env (:env ctx)
        type (if (= :ref (:t type)) (t/resolve-t env type) type)
        value (referenced-var-value ctx target type)
        type (or value type)
        label (parse/unparse target)]
    (if (function-alternative? type)
      (call-fn ctx node label type args arg-types)
      (let [inputs (or arg-types
                       (when (= :union (:t type))
                         (let [members (t/members env type)]
                           (when (every? #(= :fn (:t %)) members)
                             (infer-call-arguments ctx node args
                                                   (mapcat #(matching-arities % (count args)) members)))))
                       (mapv #(infer ctx %) args))]
        (if (some #(= :never (:t %)) (cons type inputs))
          t/never
          (or (callable-data-result ctx node target label type args inputs)
              ;; Higher-order calls pass the callback as both node and target.
              ;; Their parameter contract already checks IFn.
              (when (and (not (identical? node target)) (not value) (definitely-noncallable? ctx type))
                (report! ctx target "TSP2345" (str (t/show type) " cannot be called as a function"))
                t/never)
              (do
                (when value
                  (let [expected (t/class-type "clojure.lang.IFn")]
                    (when (= :mismatch (:status (t/sub-result env value expected)))
                      (assignable! ctx target value expected))))
                (when (contains? (t/unknown-origins type) :explicit-unknown)
                  (assignable! ctx target type (t/class-type "clojure.lang.IFn")))
                (t/unknown-result type))))))))

(defmethod special 'deliver [ctx node _]
  (let [[target value :as args] (args-of node)]
    (if (not= 2 (count args))
      (second (core-call-result ctx node))
      (let [head (first (:children node))
            {:keys [type]} (read-var ctx (:val head) head :call)
            value-type (infer ctx value)
            expected (when (callback-node? ctx target) (direct-callback-context [value-type] false))
            reference (eff ctx (infer ctx target expected))
            result (call-fn ctx node (str (:val head)) type args [reference value-type])]
        (if (or (= t/never result) (::callback-arity-error (meta reference)))
          result
          (t/with-assumption
           (apply t/union
                  (for [member (t/members (:env ctx) reference)]
                    (if (= (:name promise-type) (:name member))
                      (if (= 'promise (proofs/builtin-head ctx target)) member (t/union member t/nil-t))
                      (call-typed-value ctx target target member [value] [value-type]))))
           (t/assumption reference)))))))

(defmethod special 'add-watch [ctx node _]
  (let [[target key callback :as args] (args-of node)]
    (if (not= 3 (count args))
      (second (core-call-result ctx node))
      (let [env (:env ctx)
            head (first (:children node))
            {:keys [type]} (read-var ctx (:val head) head :call)
            reference (infer ctx target)
            key-type (infer ctx key)
            members (t/members env (eff ctx reference))
            content (if (every? #(= :atom (:t %)) members)
                      (apply t/union (map :of members))
                      t/unknown)
            inputs [key-type reference content content]
            expected (when (callback-node? ctx callback) (direct-callback-context inputs false))
            callable (infer ctx callback expected)
            result (call-fn ctx node (str (:val head)) type args [reference key-type callable])]
        (if (= t/never result)
          t/never
          (do
            (doseq [member (t/members env (eff ctx callable))
                    :when (and (not= :nil (:t member))
                               (not (::callback-arity-error (meta member)))
                               (not (and expected (seq (matching-arities member (count inputs))))))]
              (call-typed-value ctx callback callback member [key target callback callback] inputs))
            reference))))))

(defmethod special 'vswap! [ctx node _]
  (let [[target callback & arguments :as args] (args-of node)]
    (if (nil? callback)
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "vswap! expects a volatile and a callback")
          t/unknown)
      (let [reference (infer ctx target)
            contents (cell-contents ctx target reference :volatile)
            current (if (seq contents) (apply t/union contents) (located-unknown-result reference))
            inputs (into [current] (map #(infer ctx %) arguments))
            expected (when (callback-node? ctx callback) (direct-callback-context inputs false))
            callable (infer ctx callback expected)
            env (:env ctx)]
        (if (some #{t/never} (into [reference callable] inputs))
          t/never
          (do
            (doseq [[at actual contract] (cond-> [[callback callable (t/class-type "clojure.lang.IFn")]]
                                          (empty? contents) (conj [target reference (t/class-type (t/cell-classes :volatile))]))
                    :when (= :mismatch (:status (t/sub-result env (eff ctx actual) contract)))]
              (assignable! ctx at actual contract))
            (let [result (call-typed-value ctx callback callback (eff ctx callable) (cons target arguments) inputs)]
              (doseq [content (distinct contents)] (cell-write! ctx callback result content :volatile))
              result)))))))

(defmethod special 'alter-var-root [ctx node _]
  (let [[variable callback & arguments :as args] (args-of node)]
    (if (nil? callback)
      (second (core-call-result ctx node))
      (let [head (first (:children node))
            {:keys [type]} (read-var ctx (:val head) head :call)
            reference (infer ctx variable)
            explicit-inputs (mapv #(infer ctx %) arguments)
            roots (:var-symbols reference)
            current (if (= 1 (count roots))
                      (unknown-at ctx variable t/unknown :unknown-var-root (first roots))
                      (located-unknown-result reference))
            inputs (into [current] explicit-inputs)
            expected (when (callback-node? ctx callback) (direct-callback-context inputs false))
            callable (eff ctx (infer ctx callback expected))
            result (call-fn ctx node (str (:val head)) type args (into [reference callable] explicit-inputs))]
        (if (or (= t/never result) (::callback-arity-error (meta callable)))
          result
          (call-typed-value ctx callback callback callable (cons variable arguments) inputs))))))

(defmethod special 'with-bindings* [ctx node _]
  (let [[bindings callback & arguments :as args] (args-of node)]
    (if (nil? callback)
      (second (core-call-result ctx node))
      (let [head (first (:children node))
            {:keys [type]} (read-var ctx (:val head) head :call)
            bindings-type (eff ctx (infer ctx bindings))
            inputs (mapv #(infer ctx %) arguments)
            expected (when (callback-node? ctx callback) (direct-callback-context inputs false))
            callable (eff ctx (infer ctx callback expected))
            result (call-fn ctx node (str (:val head)) type args (into [bindings-type callable] inputs))]
        (if (= t/never result)
          t/never
          (do
            (check-thread-binding-keys! ctx node bindings bindings-type)
            (call-typed-value ctx callback callback callable arguments inputs)))))))

(defmethod special 'with-redefs-fn [ctx node _]
  (let [[bindings callback :as args] (args-of node)]
    (if (not= 2 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "with-redefs-fn expects two arguments")
          t/unknown)
      (let [bindings-type (infer ctx bindings)
            contextual? (callback-node? ctx callback)
            opaque? (or (not= :map (:op bindings))
                        (some (fn [[key _]] (not= :var (:op key))) (partition 2 (:children bindings))))
            body-ctx (cond-> (assoc ctx :guards-disabled? true)
                       opaque? (assoc ::opaque-root-redefs? true))
            callable (if contextual?
                       (infer body-ctx callback (direct-callback-context [] false))
                       (infer ctx callback))]
        (cond
          (some #{t/never} [bindings-type callable]) t/never
          contextual?
          (let [result (call-typed-value body-ctx callback callback (eff ctx callable) [] [])]
            (if (::opaque-root-redefs? body-ctx) t/unknown result))
          ;; An opaque callback can read rebound Vars regardless of its ordinary return type.
          :else t/unknown)))))

(defn- infer-thunk [ctx callback]
  (let [expected (when (callback-node? ctx callback) (direct-callback-context [] false))]
    (eff ctx (infer ctx callback expected))))

(defn- thunk-result [ctx callback callable]
  (if (::callback-arity-error (meta callable))
    ;; Contextual inference already reported the invalid inline parameter list.
    t/never
    (apply t/union
           (map #(call-typed-value ctx callback callback % [] [])
                (t/members (:env ctx) callable)))))

(defmethod special 'future-call [ctx node _]
  (let [[callback :as args] (args-of node)]
    (if (not= 1 (count args))
      (second (core-call-result ctx node))
      (let [head (first (:children node))
            {:keys [type]} (read-var ctx (:val head) head :call)
            callable (infer-thunk ctx callback)
            future-type (call-fn ctx node (str (:val head)) type args [callable])]
        (if (= t/never future-type)
          t/never
          (assoc future-type :future-result (dissoc (thunk-result ctx callback callable) :fresh)))))))

(defn- ordered-pcalls? [ctx]
  (and (not (:guards-disabled? ctx))
       (every? #(proofs/stable-collection-callable? ctx %) '[clojure.core/pcalls clojure.core/pmap])))

(defmethod special 'pcalls [ctx node _]
  (let [head (first (:children node))
        callbacks (args-of node)
        {:keys [type]} (read-var ctx (:val head) head :call)
        callables (mapv #(infer-thunk ctx %) callbacks)
        result (call-fn ctx node (str (:val head)) type callbacks callables)]
    ;; Evaluating a callback expression can throw immediately. Its body
    ;; runs separately, so a throwing body does not prevent construction.
    (if (or (= t/never result) (not (ordered-pcalls? ctx)))
      result
      (ordered-result-sequence (mapv #(thunk-result ctx %1 %2) callbacks callables)))))

(defmethod special 'pvalues [ctx node _]
  (let [body (dissoc ctx :recur-target)
        items (mapv #(infer-body body [%]) (args-of node))]
    (if (ordered-pcalls? ctx) (ordered-result-sequence items) t/unknown)))
