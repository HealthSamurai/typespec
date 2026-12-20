(in-ns 'typespec.check)

;; ---- function calls ----

(defn- call-shape [ftype]
  (or (::recursive-callback-shape (meta ftype)) ftype))

(defn- matching-arities [ftype n]
  (let [arities (:arities ftype)
        fits (cond
               (and (vector? arities) (= 1 (count arities)))
               (if (t/arity-fits? (first arities) n) arities [])

               (::t/dispatch (meta ftype))
               (when-let [arity (t/dispatch-arity arities n)] [arity])

               :else (filter #(t/arity-fits? % n) arities))]
    (if-let [shape (::recursive-callback-shape (meta ftype))]
      (when-let [implemented (seq (matching-arities shape n))]
        (or (seq fits) implemented))
      fits)))

(defn- callback-accepts-nil? [ctx callback arity position]
  (let [env (:env ctx)
        members (when callback (t/read-members env (eff ctx callback)))]
    (and (seq members)
         (every? (fn [member]
                   (when (= :fn (:t member))
                     (when-let [signatures (seq (matching-arities member arity))]
                       (every? (fn [{:keys [params rest kwargs]}]
                                 (let [expected (get params position (when-not kwargs rest))]
                                   (and expected
                                        (not (#{:unknown :var :ivar} (:t (t/resolve-t env expected))))
                                        (t/sub? env t/nil-t expected))))
                               signatures))))
                 members))))

(defn- call-with-nullable-map-parameters [ctx target arg-types]
  (if (and (not (:guards-disabled? ctx))
           (some ::env/map-callback-requirements (:arities target))
           (some #(t/nilable? (:env ctx) (eff ctx %)) arg-types))
    (update target :arities
            (fn [arities]
              (mapv (fn [arity]
                      (reduce-kv
                       (fn [arity position requirements]
                         (if (and (get arg-types position)
                                  (t/nilable? (:env ctx) (eff ctx (get arg-types position)))
                                  (every? (fn [[callback arity argument]]
                                            (callback-accepts-nil? ctx (get arg-types callback) arity argument))
                                          requirements))
                           (update-in arity [:params position] t/union t/nil-t)
                           arity))
                       arity (::env/map-callback-requirements arity)))
                    arities)))
    target))

(defn- contextual-call-target [ctx ftype arg-types]
  (let [target (or (when-let [target (::contextual-self-call (meta ftype))]
                     (target ctx arg-types))
                   (when-let [shape (when (::actual-call (meta ftype))
                                     (::recursive-callback-shape (meta ftype)))]
                     (let [covers? (fn [{:keys [params rest kwargs]}]
                                     (or kwargs
                                         (every? true?
                                                 (map #(t/sub? (:env ctx) (eff ctx %1) %2)
                                                      arg-types (concat params (repeat rest))))))]
                       ;; Entry arguments describe one caller, not an invariant of recursion.
                       ;; A different call still has to satisfy the implementation's hints.
                       (when-not (some covers? (matching-arities ftype (count arg-types)))
                         shape)))
                   ftype)]
    (call-with-nullable-map-parameters ctx target arg-types)))

(defn- keyword-parameter [m k]
  (some (fn [[declared ty]] (when (= (name declared) (name k)) ty))
        (concat (:req m) (:opt m))))

(defn- keyword-pair-problems [ctx expected pairs keys call-node]
  (let [given (into (array-map) (map (fn [key [_ value]] [key value]) keys pairs))
        actual {:t :map :req (update-vals given second) :opt {} :fresh true :complete-keys? true}
        shapes (map-members ctx expected)]
    (concat
     (for [[code _ _ field :as problem] (problems ctx call-node actual expected)
           :when (not= "TSP2353" code)]
       [(or (when (= :value (first field)) (first (get given (second field)))) call-node) problem])
     (for [[key [node type]] given
           :when (and (qualified-keyword? key) (get-in ctx [:env :specs key])
                      (not-every? #(or (contains? (:req %) key) (contains? (:opt %) key)) shapes))
           problem (problems ctx node type (t/ref-t key))]
       [node problem]))))

(defn- keyword-regex-problems [ctx expected extra call-node]
  (if (odd? (count extra))
    [[call-node ["TSP2554" "s/keys* expects complete keyword/value pairs"]]]
    (let [pairs (partition 2 extra)
          slots (mapv (fn [i [[node _]]] (or (plain-local ctx node) i)) (range) pairs)
          domains (into {} (map (fn [slot [[_ type]]]
                                 [slot (finite-map-keys (:env ctx) (eff ctx type))])
                               slots pairs))
          identities (vec (distinct slots))
          choices (mapv domains identities)
          variants (when (and (every? seq choices) (every? keyword? (mapcat identity choices)))
                     (bounded-combinations [choices]))]
      (if variants
        (distinct (mapcat (fn [choice]
                            (let [by-slot (zipmap identities choice)]
                              (keyword-pair-problems ctx expected pairs (map by-slot slots) call-node)))
                          variants))
        (let [key-errors (for [[[node type]] pairs
                               problem (problems ctx node type (t/prim :keyword))]
                           [node problem])]
          (or (seq key-errors)
              (map #(vector call-node %) (problems ctx call-node t/unknown expected))))))))

(defn- keyword-tail-problems [ctx expected extra call-node]
  (let [env (:env ctx)
        [tail-node] (last extra)
        items (mapv (fn [[_ type]] (eff ctx type)) extra)
        source (destructuring-sequence-map (assoc ctx :quiet true) tail-node
                                            {:t :coll :kind :seq :items items})
        actual (apply t/union
                      (for [member (t/members env source)
                            :let [member (source-record-shape env member)]]
                        (cond
                          (or (#{:map :map-of} (:t member)) (= (t/prim :map) member)) member
                          (or (= :nil (:t member)) (guards/scalar-without-keys? member)) empty-map-shape
                          :else t/unknown)))
        actual (cond-> actual
                 (and (= :map (:t actual)) (:complete-keys? actual))
                 (vary-meta assoc ::known-map-fields true))
        unrestricted? (every? (fn [{:keys [inferred req opt]}]
                                (and inferred (empty? req)
                                     (every? (comp #{:unknown :any} :t) (vals opt))))
                              (map-members ctx expected))]
    (cond
      (= t/never source)
      [[tail-node ["TSP2345" (str "keyword arguments cannot append " (t/show (peek items)) " as map entries")]]]
      unrestricted? []
      :else
      (for [[code :as problem] (problems ctx call-node actual expected)
            :when (not= "TSP2353" code)]
        [tail-node problem]))))

(defn- row-width-problems [ctx arity arg-nodes arg-types call-node]
  (let [env (:env ctx)
        captured (:captured-args arity)
        inputs (into (vec captured) arg-types)]
    (for [[columns rows] (::t/row-widths arity)
          :let [columns-type (some->> (get inputs columns) (t/resolve-t env))
                rows-type (some->> (get inputs rows) (t/resolve-t env))
                [lower upper] (when (#{:seq :sequential :vector} (:kind columns-type)) (length/bounds columns-type))]
          :when (and (some? lower) (= lower upper))
          [index row] (map-indexed vector (:items rows-type))
          :let [row-type (t/resolve-t env row)
                [row-min row-max] (when (#{:seq :sequential :vector} (:kind row-type)) (length/bounds row-type))]
          :when (and (some? row-min) (or (> row-min lower) (and row-max (< row-max lower))))]
      [(nth arg-nodes (- rows (count captured)) call-node)
       ["TSP330-01" (str "row " (inc index) " has length " (length/describe row-type)
                         ", expected " lower " to match the columns")
        {:type-path [index]}]])))

(declare compared-arguments)

(defn- callback-sites [type origin]
  (let [declaration (::t/callback-declaration (meta type))]
    (cond-> [origin]
      (and declaration (= origin (::macros/callback-origin (meta type)))
           (not= (select-keys origin [:file :pos]) (select-keys declaration [:file :pos])))
      (conj declaration))))

(defn- arg-problems [ctx {:keys [params rest kwargs keyword-regex?] :as a} arg-nodes arg-types call-node]
  (let [check-arg (fn [n at pt origins]
                    (when at
                      (if-let [[expected actual] (::callback-arity-error (meta at))]
                        (let [origin (or (::macros/callback-origin (meta pt)) (::argument-origin ctx))]
                          [[n (cond-> ["TSP2554" (str "callback expects " expected " parameter(s) in this call, got " actual)]
                                origin (conj (cond-> {:related (callback-sites pt origin)}
                                               (::macros/callback-origin (meta pt))
                                               (assoc :reasons #{:callback-arity}))))]])
                        (when-let [issues (seq (problems ctx n at pt))]
                          (for [[code msg details path :as problem] issues
                                :let [related (cond-> (if (#{"TSP2345" "TSP2531"} code) (vec origins) [])
                                                (::argument-origin ctx) (conj (::argument-origin ctx)))]]
                            [n (if (seq related)
                                 [code msg (cond-> (update details :related #(into (vec %) related))
                                             (and (= "TSP2345" code) (empty? (:reasons details))
                                                  (::env/parameter-hint (meta origins)))
                                             (update :reasons (fnil conj #{}) :parameter-hint)) path]
                                 problem)])))))
        k (count params)
        origins (::env/argument-origins (meta a))
        fixed (case k
                0 nil
                1 (when (seq arg-nodes) (check-arg (first arg-nodes) (first arg-types) (first params) (get origins 0)))
                (if (and (vector? arg-nodes) (vector? arg-types) (vector? params)
                         (not coverage/*state*) (not (::compatibility-bypasses ctx)))
                  (let [limit (min k (count arg-nodes) (count arg-types))]
                    (loop [i 0, issues nil]
                      (if (= i limit)
                        issues
                        (let [found (check-arg (nth arg-nodes i) (nth arg-types i)
                                               (nth params i) (get origins i))]
                          (recur (inc i) (if found (into (or issues []) found) issues))))))
                  (mapcat (fn [i n actual expected] (check-arg n actual expected (get origins i)))
                          (range) arg-nodes arg-types params)))
        fixed (if (::t/row-widths a)
                (concat fixed (row-width-problems ctx a arg-nodes arg-types call-node))
                fixed)]
    (if (or rest kwargs)
      (let [extra (map vector (drop k arg-nodes) (drop k (compared-arguments ctx a arg-types)))]
        (concat
         fixed
         (when rest (mapcat (fn [[n at]] (check-arg n at rest nil)) extra))
         (when kwargs
           (cond
             keyword-regex? (keyword-regex-problems ctx kwargs extra call-node)
             (odd? (count extra)) (keyword-tail-problems ctx kwargs extra call-node)
             :else
             (let [given (into {} (for [[[kn _] [vn vt]] (partition 2 extra) :when (= :kw (:op kn))] [(:val kn) [vn vt]]))
                   m (first (map-members ctx kwargs))]
               (concat
                (for [rk (keys (:req m)) :when (not (contains? given (keyword (name rk))))]
                  [call-node ["TSP2741" (str "required key " (keyword (name rk)) " is missing")]])
                (for [[gk [vn vt]] given
                      :let [exp (keyword-parameter m gk)]
                      :when (and exp vt)
                      p (problems ctx vn vt exp)]
                  [vn p])))))))
      fixed)))

(defn- unresolved-type?
  "Contains unknown/any or an unsolved variable. A rigid type parameter is a
  known type: its (possibly unknown) bound is not part of the value's type."
  [ty]
  (boolean (some #(and (map? %) (#{:ivar :var :unknown :any :all} (:t %)))
                 (tree-seq #(and (coll? %) (not (and (map? %) (= :rigid (:t %))))) seq ty))))

(defn- trusted-substitution
  "Candidates that may be used as types: not the ones the solver marks uncertain
  (an unknown lower bound or evidence it could not decompose)."
  [solved]
  (apply dissoc (:substitution solved) (:uncertain solved)))

(defn- resolve-generic-result [env type report!]
  (operators/materialize-conditionals env (t/resolve-dependent-types env type) report!))

(defn- generic-result [ctx node label state origin]
  (let [{:keys [status issues] :as solved} (solver/solve (:env ctx) state)
        issue (or (first (filter #(= :mismatch (:status %)) issues)) (first issues))
        bound? (= :bound (:origin issue))
        bound-text (when bound? (str " for generic bound " (:variable issue) " :< " (t/show (:declared-bound issue))))
        related (or (when origin [origin])
                    (when-let [declaration (and bound? (::generic-origin state))] [declaration]))
        ret (solver/substitute (:ret (first (:arities (:type state)))) (trusted-substitution solved))
        ;; Only the solver snapshot keeps unsolved ivars. Do not leak them, or an
        ;; incomplete candidate, into ordinary inference after the diagnostic.
        conditional-issue (volatile! nil)
        ret (resolve-generic-result (:env ctx)
                                    (solver/substitute ret (into {} (for [v (:vars state)] [(:id v) t/unknown])))
                                    (fn [code _ message] (when-not @conditional-issue (vreset! conditional-issue [code message]))))]
    ;; A solve snapshot is pure. Only this final solve emits, once per call.
    (when issue
      (if (= :mismatch status)
        (apply report! ctx node "TSP2345"
               (str label ": " (t/show (:left issue)) " is not assignable to " (t/show (:right issue)) bound-text)
               (when related [:related related]))
        (apply report! ctx node "TSP210-01"
               (str label ": generic call not checked" bound-text " ("
                    (str/join ", " (sort (map name (into #{} (mapcat :reasons issues))))) ")")
               :severity (if (:strict (:opts ctx)) :error :warning)
               :reasons (into #{} (mapcat :reasons issues))
               (when related [:related related]))))
    (when (and (not issue) @conditional-issue)
      (let [[code message] @conditional-issue]
        (report! ctx node code message :severity (if (:strict (:opts ctx)) :error :warning)
                 :reasons #{:deferred-conditional} :related related)))
    ;; The flag silences follow-up checks of a result that means nothing: after
    ;; a mismatch, or when the result itself is not known. A fully known result
    ;; of a merely unchecked call is still checked where it is used.
    (cond-> (cond
              (and issue (= :never (:t ret))) (t/unknown-from :unproved-never)
              ret ret
              :else t/unknown)
      (or issue @conditional-issue) (vary-meta assoc ::generic-unchecked true)
      (or @conditional-issue (= :mismatch status) (and (not= :proved status) (unresolved-type? ret)))
      (assoc :generic-failure true))))

(defn- ivar-ids [ty]
  (into #{} (keep #(when (and (map? %) (= :ivar (:t %))) (:id %))) (tree-seq coll? seq ty)))

(defn- callback-substitution
  "The partial solution as callbacks may see it. A variable that some callback
  returns can still grow from that callback's result, so its seed is only a
  start: a literal seed 0 means int?, and an empty collection says nothing."
  [partial callback-types]
  (let [growing (into #{} (mapcat #(ivar-ids (:ret (first (:arities %)))) callback-types))
        widen-all (fn [ty] (walk/postwalk
                            (fn [x] (cond (and (map? x) (= :lit (:t x))) (t/lit-prim (:val x))
                                          (and (map? x) (= :union (:t x))) (apply t/union (:types x))
                                          :else x)) ty))
        empty-seed? (fn [ty] (some #(and (map? %) (= :never (:t %))) (tree-seq coll? seq ty)))]
    (reduce (fn [sub id]
              (cond (not (contains? sub id)) sub
                    (empty-seed? (get sub id)) (dissoc sub id)
                    :else (update sub id widen-all)))
            partial growing)))

(defn- callback-context
  "Parameter types a callback may assume, or nil when they are not fully known."
  [expected partial]
  (let [context (solver/substitute expected partial)
        ca (first (:arities context))]
    (when (and (= :fn (:t context)) (= 1 (count (:arities context)))
               (not (:rest ca)) (not (:kwargs ca))
               (not-any? unresolved-type? (:params ca)))
      (:params ca))))

(defn- callback-form? [node head]
  (or (= :fn-lit (:op node))
      (case head
        (fn fn* bound-fn) true
        memfn (parse/valid-memfn? node)
        false)))

(defn- inline-callback? [ctx node]
  (callback-form? node (when (= :list (:op node)) (proofs/operator-head ctx node))))

(defn- callback-form [ctx node]
  (if (and (= :list (:op node)) (= :sym (:op (second (:children node))))
           (= 'memfn (proofs/operator-head ctx node)))
    (or (parse/memfn-form node) node)
    node))

(defn- callback-signature [ctx expected]
  (let [members (remove #(= :nil (:t %)) (t/members (:env ctx) expected))
        ty (first members)]
    (when (and (= 1 (count members)) (= :fn (:t ty)) (seq (:arities ty))
               (not-any? :kwargs (:arities ty)))
      ty)))

(defn- deferred-callback [ctx node]
  (when-let [sym (plain-local ctx node)]
    (::deferred-callback (meta (get (:locals ctx) sym)))))

(defn- callback-node? [ctx node]
  (or (inline-callback? ctx node) (deferred-callback ctx node)))

(defn- argument-type [ctx ar args i]
  (let [fixed (count (:params ar))]
    (cond
      (< i fixed) (nth (:params ar) i)
      (:rest ar) (:rest ar)
      (and (:kwargs ar) (odd? (- i fixed)))
      (let [key (nth args (dec i))]
        (when (= :kw (:op key))
          (if (:keyword-regex? ar)
            (let [{:keys [type status]} (lookup-key ctx (:kwargs ar) (:val key))]
              (when (#{:req :opt} status) type))
            (keyword-parameter (first (map-members ctx (:kwargs ar))) (:val key))))))))

(defn- common-callback-signature [ctx fits args i]
  (let [signatures (mapv #(callback-signature ctx (argument-type ctx % args i)) fits)
        inputs (fn [signature] (mapv #(select-keys % [:params :rest]) (:arities signature)))]
    (when (and (seq signatures) (every? some? signatures)
               (apply = (map inputs signatures)))
      {:t :fn :arities (apply mapv (fn [& ars] (assoc (first ars) :ret (apply t/union (map :ret ars))))
                               (map :arities signatures))})))

(def ^:private cell-constructors {'atom :atom 'volatile! :volatile})

(defn- infer-with-expected [ctx node expected]
  (let [head (when expected (proofs/builtin-head ctx node))
        cell-kind (cell-constructors head)
        ty (when cell-kind
             (t/resolve-t (:env ctx) expected))
        tail-form? (#{'let 'letfn 'do 'and 'or 'if 'if-not 'when 'when-not 'if-let 'if-some 'when-let
                      'when-some 'when-first 'cond 'case} head)
        callback? (and expected (empty? (:directives node)) (inline-callback? ctx node))
        local (when expected (deferred-callback ctx node))
        signature (when (or tail-form? callback? local) (callback-signature ctx expected))]
    (let [ctx (cond-> ctx
                (and cell-kind (= cell-kind (:t ty))) (assoc :cell-content (:of ty))
                (and tail-form? signature) (assoc ::callback-result signature))]
      (cond
        (and local signature) (record! ctx node (force-callback ctx local signature))
        (and callback? signature) (infer ctx node signature)
        :else (infer ctx node)))))

(defn- indexed-arguments [f args]
  ;; Avoid the range, lazy map and transient vector for small calls.
  (case (count args)
    0 []
    1 [(f 0 (nth args 0))]
    2 [(f 0 (nth args 0)) (f 1 (nth args 1))]
    3 [(f 0 (nth args 0)) (f 1 (nth args 1)) (f 2 (nth args 2))]
    (into [] (map-indexed f) args)))

(defn- infer-call-arguments [ctx call-node arg-nodes fits]
  ;; Callback recognition ignores annotations. A cell constructor can use
  ;; the expected content type only on an unannotated call.
  (let [types (indexed-arguments
               (fn [i arg]
                 (let [head (when (= :list (:op arg)) (proofs/operator-head ctx arg))]
                   (cond
                     (and (or (callback-form? arg head) (deferred-callback ctx arg))
                          (some #(callback-signature ctx (argument-type ctx % arg-nodes i)) fits))
                     nil

                     (and (cell-constructors head) (empty? (:directives arg)) (not (env/tag-node arg)))
                     (let [params (map #(argument-type ctx % arg-nodes i) fits)]
                       (infer-with-expected ctx arg (when (and (seq params) (apply = params)) (first params))))

                     :else (infer ctx arg))))
               arg-nodes)]
    (if (some nil? types)
      (let [possible (filter #(every? (fn [[_ [code]]] (= "TSP210-01" code))
                                      (arg-problems ctx % arg-nodes types call-node)) fits)
            candidates (or (seq possible) (when (= 1 (count fits)) fits))]
        (indexed-arguments
         (fn [i arg]
           (or (nth types i)
               (if-let [expected (common-callback-signature ctx candidates arg-nodes i)]
                 (infer ctx arg expected)
                 (infer ctx arg))))
         arg-nodes))
      types)))

(defn- generic-arity-state [state arity]
  (let [active (ivar-ids arity)]
    (-> state
        (assoc-in [:type :arities] [arity])
        (update :vars #(filterv (comp active :id) %)))))

(defn- contextual-generic-callback [ctx actual params]
  (let [exposed (t/dispatch-arity (get-in actual [:body :arities]) (count params))
        state (solver/instantiate (or (:partial-target actual) actual))
        inputs (into (vec (:captured-args actual)) params)
        arity (t/dispatch-arity (get-in state [:type :arities]) (count inputs))]
    (cond
      (or (nil? exposed) (nil? arity))
      {:mismatch :callback-arity :left actual
       :right {:t :fn :arities [{:params params :ret t/unknown}]}}

      (not (or (:composition exposed) (:kwargs arity)))
      (let [expected (concat (:params arity) (repeat (:rest arity)))
            state (reduce (fn [current [input target]]
                            (solver/constrain current input target :callback-argument))
                          (generic-arity-state state arity) (map vector inputs expected))
            solved (solver/solve (:env ctx) state)]
        (case (:status solved)
          :proved (let [ret (resolve-generic-result (:env ctx)
                                                    (solver/substitute (:ret arity) (trusted-substitution solved))
                                                    (fn [& _]))]
                    (when-not (unresolved-type? ret)
                      {:type {:t :fn :arities [{:params params :ret ret}]}}))
          :mismatch (assoc (first (filter #(= :mismatch (:status %)) (:issues solved))) :mismatch :callback-contract)
          nil)))))

(defn- constrain-generic-arguments [ctx state arity arguments]
  (let [parameters (concat (:params arity) (repeat (:rest arity)))
        entries (mapv (fn [i expected arg] (assoc arg :i i :expected expected))
                      (range) parameters arguments)
        ordinary-types (mapv (fn [{:keys [node type]}]
                               (or type (when-not (callback-node? ctx node)
                                          (or (infer ctx node) t/unknown))))
                             entries)
        later? (mapv (fn [{:keys [expected]} actual]
                       (or (nil? actual) (and (= :all (:t actual)) (= :fn (:t expected)))))
                     entries ordinary-types)
        ordinary-state (reduce (fn [st [entry actual]]
                                 (solver/constrain st (eff ctx actual) (:expected entry) {:argument (:i entry)}))
                               state
                               (keep (fn [[entry actual pending?]] (when-not pending? [entry actual]))
                                     (map vector entries ordinary-types later?)))
        pending (keep (fn [[entry pending?]] (when pending? (:expected entry)))
                      (map vector entries later?))
        partial (when (seq pending)
                  (callback-substitution (trusted-substitution (solver/solve (:env ctx) ordinary-state))
                                         pending))
        callbacks (mapv (fn [{:keys [node expected]} actual pending?]
                          (when pending?
                            (let [params (callback-context expected partial)]
                              (if actual
                                (or (when params (contextual-generic-callback ctx actual params)) {:type actual})
                                {:type (if params
                                         (infer ctx node {:t :fn :arities [{:params params :ret t/unknown}]})
                                         (do (infer ctx node) t/unknown))}))))
                        entries ordinary-types later?)
        state (reduce (fn [st [{:keys [i expected]} callback]]
                        (if-let [{:keys [mismatch left right type]} callback]
                          (solver/constrain st (if mismatch left (eff ctx type)) (if mismatch right expected)
                                            {:argument i :callback true} mismatch)
                          st))
                      ordinary-state (map vector entries callbacks))]
    [state (mapv #(or (:type %1) %2) callbacks ordinary-types)]))

(defn- call-generic
  "Infer ordinary arguments for the dispatched rank-1 arity before contextual callbacks.
  Typed arguments are used by apply-type; node arguments are visited at most once."
  [ctx node label ftype arg-nodes typed-args]
  (let [captured (:captured-args ftype)
        origin (::extern-origin (meta ftype))
        state (assoc (solver/instantiate (or (:partial-target ftype) ftype))
                     ::generic-origin (::generic-origin (meta ftype)))
        arities (get-in state [:type :arities])
        n (count (or typed-args arg-nodes))
        arity (t/dispatch-arity arities (+ n (count captured)))
        exposed (t/dispatch-arity (get-in ftype [:body :arities]) n)]
    (cond
      (some :kwargs arities)
      (do (when-not typed-args (run! #(infer ctx %) arg-nodes))
          (report! ctx node "TSP210-01" "generic keyword argument contracts are unsupported"
                   :severity (if (:strict (:opts ctx)) :error :warning))
          (assoc t/unknown :generic-failure true))
      (not arity)
      (do (when-not typed-args (run! #(infer ctx %) arg-nodes))
          (apply report! ctx node "TSP2554"
                 (str label " expects "
                      (str/join " or " (map #(str (t/arity-minimum %) (when (:rest %) "+"))
                                           (get-in ftype [:body :arities])))
                      " argument(s), got " n)
                 (when origin [:related [origin]]))
          (assoc t/unknown :generic-failure true))
      :else
      (let [state (generic-arity-state state arity)
            entries (concat (map #(hash-map :type %) captured)
                            (if typed-args (map #(hash-map :type %) typed-args)
                                (map #(hash-map :node %) arg-nodes)))
            [state types] (constrain-generic-arguments ctx state arity entries)]
        (if (some #(= :never (:t %)) types)
          t/never
          (let [ret (generic-result ctx node label state origin)
                ret (if (and (= :never (:t ret))
                             (some #(or (= :any (:t %)) (t/assumption %)) types))
                      (t/unknown-from :unproved-never) ret)
                steps (:composition exposed)]
            (when (and coverage/*state* (not (:generic-failure ret)) (not (::generic-unchecked (meta ret))))
              (coverage/checked! ctx node :call))
            (if (and steps (not (:generic-failure ret)))
              (or (run-composition ctx node steps ret) (assoc t/unknown :generic-failure true))
              ret)))))))

(defn- closest-arity-index [arg-nodes problems]
  (let [positions (zipmap arg-nodes (range))
        call-position (count arg-nodes)]
    (->> problems
         (map-indexed vector)
         (sort-by (fn [[i issues]]
                    (let [rejected (->> issues
                                        (keep (fn [[node [code]]]
                                                (when (not= "TSP210-01" code)
                                                  (get positions node call-position))))
                                        distinct
                                        sort)]
                      [(count rejected) (mapv - rejected) (- i)])))
         ffirst)))

(defn- fixed-unary-overloads? [fits]
  (and (<= 2 (bounded-count 9 fits) 8)
       (every? (fn [{:keys [params rest kwargs]}]
                 (and (= 1 (count params)) (not (or rest kwargs))))
               fits)))

(declare ^:private floating-arithmetic-result)

(defn- shared-unknown-problem-origin [problems]
  (when-let [origin (get-in (first problems) [1 2 :unknown-origin])]
    (when (every? (fn [[_ [code _ details]]]
                    (and (= "TSP210-01" code) (= #{:unknown} (:reasons details))
                         (= origin (:unknown-origin details))))
                  problems)
      origin)))

(defn- incomplete-arithmetic-origin [arg-types all possible candidates]
  (let [operator (::arithmetic-operator (first candidates))]
    (when (and operator (seq possible) (not coverage/*state*)
               (every? #(= operator (::arithmetic-operator %)) candidates)
               (not-any? #(= :any (:t %)) arg-types))
      ;; A candidate that only fits after stripping nil may have a different cause.
      (shared-unknown-problem-origin (mapcat #(nth all %) possible)))))

(defn- failed-single-result [ctx {:keys [ret] operator ::arithmetic-operator} arg-types issues]
  ;; Removing nil can only change which overload wins or reveal a nil
  ;; boundary on another candidate. Here all issues are already selected.
  (doseq [[pn [code msg extra location]] issues]
    (apply report! ctx (problem-site pn code location) code msg (mapcat identity extra)))
  (or (when (and operator (some #(= "TSP210-01" (first (second %))) issues))
        (floating-arithmetic-result ctx operator arg-types ret))
      ret))

(defn- failed-call-result [ctx node fits arg-nodes arg-types all]
  ;; Incomplete evidence is not a mismatch. Prefer a candidate whose known
  ;; arguments fit, but still emit its uncertainty.
  (let [incomplete? (fn [problems] (every? #(= "TSP210-01" (first (second %))) problems))
        incomplete (keep-indexed (fn [i ps] (when (and (seq ps) (incomplete? ps)) i)) all)
        non-nil (mapv #(t/remove-nil (:env ctx) (eff ctx %)) arg-types)
        ;; All candidates already failed. With unchanged arguments none
        ;; can become viable beyond those already in incomplete.
        non-nil-problems (when-not (every? true? (map identical? arg-types non-nil))
                           (map #(arg-problems (assoc ctx :quiet true) % arg-nodes non-nil node) fits))
        nil-only (first (keep-indexed (fn [i ps] (when (empty? ps) i)) non-nil-problems))
        nil-compatible (when non-nil-problems
                         (keep-indexed (fn [i ps] (when (incomplete? ps) i)) non-nil-problems))
        unchecked? (some #(= "TSP210-01" (first (second %))) (mapcat identity all))
        i (or (first incomplete) nil-only (if (next fits) (closest-arity-index arg-nodes all) 0))
        issues (if (and (::argument-origin ctx) (fixed-unary-overloads? fits)
                        (= (count incomplete) (count fits))
                        (= :unknown (:t (t/resolve-t (:env ctx) (first arg-types)))))
                 (let [domain (apply t/union (map (comp first :params) fits))]
                   (arg-problems ctx {:params [domain]} arg-nodes arg-types node))
                 (nth all i))]
    (doseq [[pn [code msg extra location]] issues]
      (apply report! ctx (problem-site pn code location) code msg (mapcat identity extra)))
    (if unchecked?
      (do
        ;; A merely incomplete candidate must not hide a possible nil boundary
        ;; on another viable overload.
        (doseq [[pn [code msg extra]]
                (distinct (for [j nil-compatible
                                problem (nth all j)
                                :when (and (= "TSP2531" (first (second problem)))
                                           (not (some #{problem} (nth all i))))]
                            problem))]
          (apply report! ctx pn code msg (mapcat identity extra)))
        (let [possible (if nil-compatible (distinct (concat incomplete nil-compatible)) incomplete)
              candidates (if (seq possible) (map #(nth fits %) possible) fits)
              returns (distinct (map (fn [{:keys [ret] operator ::arithmetic-operator}]
                                       (or (when operator (floating-arithmetic-result ctx operator arg-types ret)) ret))
                                     candidates))]
          (if (next returns)
            (if-let [origin (incomplete-arithmetic-origin arg-types all possible candidates)]
              (t/with-unknown-source t/unknown origin)
              t/unknown)
            (first returns))))
      (:ret (nth fits i)))))

(defn- overload-gap! [ctx node reason message]
  (coverage/uncovered! ctx node reason)
  (when (#{:warning :error} (get-in ctx [:opts :levels 'TSP410-02]))
    (report! ctx node "TSP410-02" message :severity :warning :reasons #{reason})))

(defn- written-overload-result [ctx node arities arg-types vague?]
  (let [env (assoc (:env ctx) :strict-nil true)
        returns (distinct (map #(or (specialize-call-return ctx node % arg-types nil) t/unknown) arities))]
    (if (next returns)
      (or (when (and (not vague?) (<= (count returns) 8))
            (first (filter (fn [candidate]
                             (every? #(= :proved (:status (t/contract-sub-result env candidate %))) returns))
                           (sort-by t/show returns))))
          (do (overload-gap! ctx node :overload-return "the matching overloads have no proved common result")
              t/unknown))
      (first returns))))

(declare ^:private check-protocol-call!)

(defn- never-type? [env type]
  (= :never (:t (if (= :ref (:t type)) (t/resolve-t env type) type))))

(defn- uncertain-call-return [ctx type]
  (if (never-type? (:env ctx) type) (t/unknown-from :unproved-never) type))

(defn- call-arguments-proved? [ctx arity node arg-nodes arg-types]
  (let [bypasses (volatile! #{})
        ctx (assoc ctx :quiet true ::compatibility-bypasses bypasses)]
    (and (not-any? t/assumption arg-types)
         (empty? (arg-problems ctx arity arg-nodes arg-types node))
         (empty? @bypasses))))

(defn- split-unary-overload [ctx node ftype fits arg-nodes [argument]]
  (when (and (or (::t/written-overloads (meta ftype)) (::extern-origin (meta ftype)))
             (not (::t/protocol-method (meta ftype)))
             (fixed-unary-overloads? fits)
             (not-any? #(or (:composition %) (:deferred-call %) (:record-fields %)) fits))
    (let [members (vec (take 9 (t/members (:env ctx) (eff ctx argument))))]
      (when (and (<= 2 (count members) 8)
                 (not (t/assumption argument))
                 (not-any? unresolved-type? members))
        (let [choices (binding [coverage/*state* nil]
                        (mapv (fn [member]
                                (filterv #(call-arguments-proved? ctx % node arg-nodes [member]) fits))
                              members))]
          (when (every? #(= 1 (count %)) choices)
            (apply t/union (map (comp :ret first) choices))))))))

(defn- ambiguous-overload-return? [vague? matches selected]
  (and vague?
       ;; The last unary keyword overload covers every input and includes nil.
       (not= 'clojure.core/keyword (get-in selected [:deferred-call :operator]))
       (next (distinct (map :ret matches)))))

(defn- callback-parameter-origin [ctx node ftype]
  (when-let [param (plain-local ctx (first (:children node)))]
    (when (and (contains? (:params ctx) param) (identical? ftype (get (:locals ctx) param)))
      (::macros/callback-origin (meta ftype)))))

(defn- callback-arity-details [ctx node ftype n origin]
  (if origin
    {:related (callback-sites ftype origin)}
    (when-let [site (callback-parameter-origin ctx node ftype)]
      (let [input (::macros/unary-any-input (meta ftype))]
        (cond-> {:related (callback-sites ftype site) :reasons #{:callback-arity}}
          (and input (zero? n) (= 1 (count (:children node)))
               (= (:file site) (get-in ctx [:file :file])) (not (:synthetic node)))
          (assoc :fixes [{:risk "review" :title "Declare a zero-argument Malli callback"
                          :edits [{:range input :text "[:cat]"}]}]))))))

(defn- normalize-binding-args [ctx fits args sites node]
  ;; Only inferred destructuring gets Clojure's sequence conversion. A
  ;; caller of a declared map contract still has to supply a map.
  (let [positions (::env/map-parameters (first fits))]
    (if (and positions (not (next fits)) (not (:guards-disabled? ctx))
             (not (::opaque-root-redefs? ctx)) (not (::representative-spread? ctx)))
      (reduce-kv
       (fn [inputs i sym]
         (let [input (nth inputs i nil)]
           (if (and (= :seq (:kind input)) (:items input) (proofs/stable-proof-var? (:env ctx) sym))
             (assoc (vec inputs) i (destructuring-map-input ctx (or (nth sites i nil) node) input))
             inputs)))
       args positions)
      args)))

(declare ^:private selected-editor-node?)

(defn- record-overload! [ctx node arities argc selected]
  ;; The same call can be visited under different assumptions. Only
  ;; publish a choice if the observations agree at this source position.
  (let [head (first (:children node))]
    (when (and (= :sym (:op head)) (selected-editor-node? ctx head))
      (let [pos (:pos head)
            index (when selected (first (keep-indexed #(when (identical? selected %2) %1) arities)))
            choice (when index [arities argc index])
            prior (get (:choices @*callables*) pos choice)]
        (vswap! *callables* assoc-in [:choices pos] (when (= prior choice) choice))))))

(defn- editor-callables [{:keys [entries choices]}]
  (if (seq choices)
    (mapv (fn [{:keys [pos type] :as entry}]
            (let [[arities argc index] (get choices pos)]
              (if (and index (= arities (:arities type)))
                (assoc entry :overload [argc index])
                entry)))
          entries)
    entries))

(defn- atom-option-index [args option]
  ;; setup-reference builds a hash-map. The last occurrence wins, and an
  ;; unknown later key may override an earlier literal option.
  (when (odd? (count args))
    (loop [i (- (count args) 2)]
      (when (pos? i)
        (let [key (nth args i)]
          (when (or (= :kw (:op key)) (#{:lit :nil} (:t key)))
            (if (= option (:val key)) (inc i) (recur (- i 2)))))))))

(def ^:private contextual-operation-type
  (with-meta (t/prim :fn) {::contextual-operation true}))

(defn- comp-constructor? [arity]
  (= 'clojure.core/comp (get-in arity [:deferred-call :operator])))

(defn- composition-inputs [ctx args]
  ;; The rightmost stage supplies the input type of its neighbor. Keep the
  ;; other inline functions pending until compose-shape reaches them.
  (when (and (> (count args) 1) (not (::representative-spread? ctx))
             (proofs/stable-collection-callable? ctx 'clojure.core/comp))
    (let [pending? #(and (callback-node? ctx %) (empty? (:directives %)) (not (env/tag-node %)))
          pending (mapv pending? (butlast args))]
      (when (some identity pending)
        (let [types (mapv (fn [arg delay?] (if delay? contextual-operation-type (infer ctx arg)))
                          args (conj pending false))]
          (when (some #{t/never} types)
            (doseq [[arg delay?] (map vector args pending) :when delay?] (infer ctx arg)))
          types)))))

(defn- contextual-operation-inputs [ctx args [arity & others]]
  ;; An alias can retain a deferred core operation even after partial application.
  ;; Leave its inline callback for the operation that knows the input types.
  (when-let [op (and (empty? others) (get-in arity [:deferred-call :op]))]
    (when-let [index (case op
                       :atom (atom-option-index (into (vec (:captured-args arity)) args) :validator)
                       (:map :pmap :mapcat) (when (and (next args) (proofs/stable-mapping? ctx op)) 0)
                       (:reduce :reduce-kv :reductions :sorted-map-by :sorted-set-by) 0
                       (:update-keys :update-vals :swap! :swap-vals! :set-validator!) 1
                       nil)]
      (let [slot (- index (count (:captured-args arity)))
            f (get args slot)]
        (when (and f (callback-node? ctx f) (empty? (:directives f)) (not (env/tag-node f))
                   (not (::representative-spread? ctx))
                   (proofs/stable-collection-callable? ctx (symbol "clojure.core" (name op))))
          (let [types (mapv #(if (identical? f %)
                               contextual-operation-type
                               (infer ctx %)) args)]
            (when (some #{t/never} types) (infer ctx f))
            types))))))

(defn- call-fn [ctx node fname ftype arg-nodes & [typed-args]]
  (if (= :all (:t ftype))
    (call-generic ctx node fname ftype arg-nodes typed-args)
    (let [n (count arg-nodes)
          origin (::extern-origin (meta ftype))
          initial-fits (matching-arities ftype n)
          arg-types (or typed-args
                        (when (and (identical? builtins/trampoline-arity (first initial-fits))
                                   (callback-node? ctx (first arg-nodes)))
                          (let [inputs (mapv #(infer ctx %) (rest arg-nodes))]
                            (into [(infer ctx (first arg-nodes) (direct-callback-context inputs false))] inputs)))
                        (when (and (not (next initial-fits)) (comp-constructor? (first initial-fits)))
                          (composition-inputs ctx arg-nodes))
                        (contextual-operation-inputs ctx arg-nodes initial-fits)
                        (infer-call-arguments ctx node arg-nodes initial-fits))
          arg-types (normalize-binding-args ctx initial-fits arg-types arg-nodes node)
          stopped? (some #(= :never (:t %)) arg-types)
          target (contextual-call-target ctx ftype arg-types)
          ars (:arities (call-shape target))
          fits (if (identical? ftype target) initial-fits (matching-arities target n))]
    (cond
      (and (seq ars) (empty? fits)) (do (report! ctx node "TSP2554"
                                         (str fname " expects " (str/join " or " (distinct (map #(str (t/arity-minimum %) (when (or (:rest %) (:kwargs %)) "+")) ars)))
                                              " argument(s), got " n)
                                         (callback-arity-details ctx node ftype n origin))
                        (if stopped? t/never (uncertain-call-return ctx (apply t/union (map :ret ars)))))
      stopped? t/never
      (empty? ars) (or (:ret ftype) t/unknown)
      :else (let [argument-ctx (cond-> ctx origin (assoc ::argument-origin origin))
                  ;; Keep overload checks lazy. With a single signature there is
                  ;; no need to build lazy sequences of candidates and indices.
                  single? (not (next fits))
                  problems (if single?
                             [(arg-problems argument-ctx (first fits) arg-nodes arg-types node)]
                             (map #(arg-problems argument-ctx % arg-nodes arg-types node) fits))
                  passing (if single?
                            (when (empty? (first problems)) [0])
                            (keep-indexed (fn [i ps] (when (empty? ps) i)) problems))
                  i (first passing)
                  vague? (and i (not single?)
                              (some #(#{:unknown :any} (:t (t/resolve-t (:env ctx) %))) arg-types))]
              (when (and *callables* (not single?))
                (record-overload! ctx node ars n (when (and i (not vague?)) (nth fits i))))
              (if i
                (let [dispatch-proved? (if-let [[protocol method] (::t/protocol-method (meta target))]
                                         (check-protocol-call! ctx (or (first arg-nodes) node) protocol method n (first arg-types))
                                         true)
                      matches (if single? fits (map #(nth fits %) passing))
                      selected (nth fits (if vague? (last passing) i))
                      multiple? (and (::t/written-overloads (meta target)) (next passing))
                      result (cond
                               multiple? (written-overload-result ctx node matches arg-types vague?)
                               (ambiguous-overload-return? vague? matches selected) t/unknown
                               :else (or (specialize-call-return ctx node selected arg-types arg-nodes) t/unknown))]
                  (when (and coverage/*state* dispatch-proved?) (coverage/checked! ctx node :call))
                  (if (and (never-type? (:env ctx) result)
                           (or (not dispatch-proved?)
                               (not-every? #(call-arguments-proved? ctx % node arg-nodes arg-types)
                                           (if multiple? matches [selected]))))
                    (t/unknown-from :unproved-never)
                    result))
                (if-let [ret (split-unary-overload ctx node target fits arg-nodes arg-types)]
                  (do (when coverage/*state* (coverage/checked! ctx node :call)) ret)
                  (uncertain-call-return
                   ctx (if single?
                         (failed-single-result argument-ctx (first fits) arg-types (first problems))
                         (failed-call-result argument-ctx node fits arg-nodes arg-types problems))))))))))
