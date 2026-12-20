(in-ns 'typespec.check)

(defn infer-body
  ([ctx forms] (infer-body ctx forms nil))
  ([ctx forms expected] (infer-body ctx forms expected nil))
  ([ctx forms expected after]
   (loop [[form & more] forms, ctx ctx, result t/nil-t]
     (if form
       (let [reachable? (not= :never (:t result))
             continuation (when (and reachable? (or after (seq more))
                                     (let [head (proofs/builtin-head ctx form)]
                                       (or (#{'do 'if 'if-not 'when 'when-not 'if-let 'when-let 'if-some 'when-some 'when-first} head)
                                           (and (= 'assert head) (= :enabled (get-in ctx [:opts :assert-mode]))))))
                            (volatile! nil))
             analysis (cond-> ctx
                        (not reachable?) (dissoc :recur-target)
                        (seq more) non-tail
                        continuation (assoc ::form-continuation [form continuation]))
             ;; Keep diagnostics for later forms without adding dead loop edges.
             inferred (infer-with-expected analysis form (when-not (seq more) expected))
             result (if reachable? inferred result)
             ctx (if-let [surviving (some-> continuation deref)]
                   ;; Keep narrowing from this statement, but only the final
                   ;; expression can jump back to the enclosing function or loop.
                   (cond-> (dissoc surviving ::form-continuation)
                     (:recur-target ctx) (assoc :recur-target (:recur-target ctx))
                     (nil? (:recur-target ctx)) (dissoc :recur-target)
                     (::form-continuation ctx) (assoc ::form-continuation (::form-continuation ctx)))
                   ctx)
             ctx (if (and reachable? (or after (seq more)) (not= t/never inferred))
                   (call-success-context ctx form)
                   ctx)
             initialized (when (not= :never (:t result))
                           (seq (body-initializers ctx form)))]
         (recur more (cond-> ctx initialized (update :initialized-vars (fnil into #{}) initialized)) result))
       (do
         (when (and after (not= :never (:t result)))
           (vreset! after ctx))
         result)))))

(defn- infer-bound-body [ctx forms expected]
  (let [stopped (::binding-stop ctx)
        analysis (cond-> (dissoc ctx ::binding-stop)
                   stopped (dissoc :recur-target))
        result (infer-body analysis forms expected)]
    (or stopped result)))

(defn- fn-bodies [node]
  (if (= :fn-lit (:op node))
    (when-let [params (parse/reader-fn-parameters node)]
      [(assoc params :body [{:op :list :children (:children node) :pos (:pos node) :synthetic true}]
                     :reader? true :reader-pos (:pos node))])
    (let [more (rest (:children node))
          more (if (= :sym (:op (first more))) (rest more) more)
          bodies (if (= :vector (:op (first more))) [more]
                     (for [l more :when (= :list (:op l))] (:children l)))]
      (mapv (fn [[params & body]] (assoc (env/split-params params) :params params :body body)) bodies))))

(declare ^:private check-return!)

(defn- infer-fn-branch [ctx {:keys [params fixed rest body reader? reader-pos ::callback-lookup-fact
                                     ::padded-reducer]} contracts]
  (binding-syntax! ctx params true)
  (check-primitive-arity! ctx params fixed rest)
  (check-tag-resolution! ctx params :return)
  (let [ctx (dissoc ctx ::expected-npe)
        env (:env ctx)
        file (:file ctx)
        contracts (seq contracts)
        single (when-not (next contracts) (first contracts))
        kwargs (when (= :map (:op rest)) (env/pattern-type env file rest))
        ptypes (cond
                 (and single (= (count fixed) (count (:params single)))) (mapv t/union (:params single))
                 contracts (mapv (fn [i] (apply t/union (map #(nth (:params %) i) contracts))) (range (count fixed)))
                 :else (mapv #(or (:declared-parameter-type %) (env/pattern-type env file %)) fixed))
        reader-origin (when (and reader-pos (not contracts)
                                 (or (not (:quiet ctx)) (::infer-return-provenance ctx))
                                 (or rest (some #(identical? t/unknown %) ptypes)))
                        (assoc reader-pos :end-row (:row reader-pos) :end-col (+ 2 (:col reader-pos))))
        c (reduce-kv (fn [c i p]
                       (let [ty (nth ptypes i)
                             primitive (when (and contracts (= 'double (:val (env/tag-node p)))
                                                  (not (:declared-parameter-type p)))
                                         (env/hint-type file p))
                             body-type (if contracts
                                         (or primitive ty)
                                         (untyped-parameter c (cond-> p reader-origin (assoc :pos reader-origin)) ty))
                             bound (cond-> (dissoc (bind-pattern (assoc c ::declared-hint? (or primitive (nil? contracts)))
                                                                p body-type)
                                                   ::declared-hint?)
                                     (and contracts (= :sym (:op p)))
                                     (assoc-in [:contextual-params (:val p)] {:source :callback :parameter (inc i) :type ty}))]
                         (when contracts
                           (record! bound p (get-in bound [:locals (:val p)] ty)))
                         bound))
                     (dissoc ctx ::binding-stop) fixed)
        c (cond-> c (and reader? (seq ptypes)) (bind '% (if reader-origin (get-in c [:locals '%1]) (first ptypes))))
        c (if-let [[collection-binding index evidence] callback-lookup-fact]
            (let [names (cond-> [(:val (nth fixed index))] (and reader? (zero? index)) (conj '%))]
              (update c evidence (fnil into #{})
                      (map #(vector collection-binding (get-in c [:binding-ids %])) names)))
            c)
        c (if-let [{:keys [size row-width]} padded-reducer]
            (let [[receiver index] (mapv #(get-in c [:binding-ids (:val %)]) fixed)]
              (cond-> (-> c
                          (update ::padded-index-bounds (fnil into #{})
                                  [[size index] [size ['clojure.core/inc index]]])
                          (update ::index-below-count (fnil into #{})
                                  [[receiver index] [receiver ['clojure.core/inc index]]]))
                row-width (assoc-in [::rectangular-vector-axes receiver] [size row-width])))
            c)
        declared-rest (:declared-rest-arity rest)
        rest-of (when (and rest (not kwargs))
                  (if (seq contracts)
                    (apply t/union (mapcat #(concat (drop (count fixed) (:params %))
                                                   (when-let [r (:rest %)] [r])) contracts))
                    (or (:rest declared-rest) t/unknown)))
        tail {:t :coll :kind :seq :min-count 1
              :of (if contracts rest-of
                      (untyped-rest-element ctx (cond-> rest (and rest reader-origin) (assoc :pos reader-origin)) rest-of))}
        c (if rest
            (bind-pattern c rest (cond kwargs kwargs
                                       declared-rest (arity-body-tail c (count fixed) declared-rest)
                                       (= t/never rest-of) t/nil-t
                                       (or (empty? contracts)
                                           (some #(= (count fixed) (t/arity-minimum %)) contracts))
                                       (t/union tail t/nil-t)
                                       :else tail))
            c)
        return-hint (env/hint-type file params)
        declared-return (:declared-return-type params)
        expected-result (or declared-return return-hint
                            (when (and contracts (not (identical? t/unknown (:ret single))))
                              (callback-signature ctx (if single (t/union (:ret single)) (apply t/union (map :ret contracts))))))
        {:keys [forms pre tests post]} (env/function-conditions params body)
        facts (when (seq tests)
                (env/pre-facts env (assoc file :locals (set (keys (:locals ctx)))) params body))
        c (check-body-preconditions c params pre facts tests post)
        c (assoc c :recur-target {:arity (+ (count fixed) (if rest 1 0))})
        result (infer-bound-body c forms expected-result)]
    (when return-hint
      (coverage/hint! ctx (env/tag-node params) :declared :return result return-hint))
    (if declared-return
      (check-return! c (or (last forms) params) result declared-return "Malli function result")
      (when (and return-hint (seq forms))
        (check-return! c (last forms) result return-hint)))
    (let [inputs (if (seq contracts)
                   (mapv #(or (env/hint-type file %1) %2) fixed ptypes)
                   ptypes)]
      (cond-> {:params (if (and (empty? tests) (some #(= "double" (:as %)) inputs))
                         (mapv (partial env/compiler-argument-type file) fixed inputs)
                         inputs)
               :rest rest-of
               :ret (or declared-return return-hint (if (seq contracts) (eff ctx result) result))}
        (:rest-min declared-rest) (assoc :rest-min (:rest-min declared-rest))
        kwargs (assoc :kwargs kwargs)))))

(defn- callback-branch-shape [ctx {:keys [params fixed rest]}]
  (let [{:keys [env file]} ctx
        kwargs? (= :map (:op rest))]
    (cond-> {:params (mapv #(env/pattern-type env file %) fixed)
             :ret (or (env/hint-type file params) t/unknown)}
      kwargs? (assoc :kwargs (env/pattern-type env file rest))
      (and rest (not kwargs?)) (assoc :rest t/unknown))))

(defn- infer-unused-callback [ctx node]
  (let [branches (when (and (empty? (:directives node)) (empty? (:meta node))
                             (or (= :fn-lit (:op node)) (#{'fn 'fn*} (proofs/builtin-head ctx node))))
                   (seq (fn-bodies node)))]
    (if (and branches
             (every? #(and (empty? (:directives %)) (empty? (:meta %)))
                     (mapcat #(tree-seq :children :children (:params %)) branches)))
      (do
        (doseq [{:keys [params fixed rest]} branches]
          (binding-syntax! ctx params true)
          (check-primitive-arity! ctx params fixed rest))
        (record! ctx node (with-meta {:t :fn :arities (mapv #(callback-branch-shape ctx %) branches)}
                            {::t/native-closure true})))
      (infer ctx node))))

(defn- recursive-callback-type [ctx bodies positional? expected]
  (let [shape (with-meta {:t :fn :arities (mapv #(callback-branch-shape ctx %) bodies)}
                {::t/dispatch positional?})]
    ;; The callback's caller supplies types for its own calls. Recursion can
    ;; also use other arities implemented by the function.
    (if expected (vary-meta expected assoc ::recursive-callback-shape shape) shape)))

(defn- infer-dispatched-callback [ctx node expected bodies {:keys [checked-branches finishing?]}]
  (let [shapes (mapv (fn [i {:keys [fixed rest]}]
                       {:i i :params (vec (repeat (count fixed) t/unknown)) :rest (when rest t/unknown)})
                     (range) bodies)
        positional? (not-any? #(= :map (:op (:rest %))) bodies)
        targets (:arities expected)
        plans (when positional? (mapv #(t/dispatch-plan shapes %) targets))
        contracts (group-by (comp :i first) (mapcat identity plans))
        branch-selected? (cond
                           finishing? (complement @checked-branches)
                           (and checked-branches expected positional?) contracts
                           :else (constantly true))
        name-node (second (:children node))
        name (when (and (= :list (:op node)) (= :sym (:op name-node))) (:val name-node))
        self-type (when name (recursive-callback-type ctx bodies positional? expected))
        siblings (when (and name positional? (> (count bodies) 1)) (volatile! #{}))
        ;; Bound repeated exploration of different arities even on an acyclic path.
        budget (when siblings (volatile! 64))
        ctx (dissoc ctx :recur-target :load-time?)]
    (letfn [(check-branch [analysis i contracts active]
              (when (and checked-branches (not (:quiet analysis)))
                (vswap! checked-branches conj i))
              (infer-fn-branch
               (if self-type
                 (bind analysis name
                       (cond-> self-type
                         siblings (vary-meta assoc ::contextual-self-call (partial check-sibling (conj active i))))
                       :declaration name-node)
                 analysis)
               (nth bodies i) contracts))
            (check-sibling [active caller arg-types]
              (when-let [{:keys [i]} (t/dispatch-arity shapes (count arg-types))]
                (when (and (not (contains? active i)) (pos? @budget))
                  (vswap! budget dec)
                  (when (or (:quiet ctx) (not (:quiet caller)))
                    (vswap! siblings conj i))
                  (let [analysis (cond-> ctx
                                   (:quiet caller) (assoc :quiet true)
                                   (:guards-disabled? caller) (assoc :guards-disabled? true)
                                   (::opaque-root-redefs? caller) (assoc ::opaque-root-redefs? true))
                        arity (check-branch analysis i (:arities (direct-callback-context arg-types)) active)]
                    {:t :fn :arities [arity]}))))]
      (let [indices (range (count bodies))
            ;; Analyze the external entry arities before deciding which siblings
            ;; still need an ordinary check.
            contextual (when siblings
                         (into {} (for [i indices :when (and (branch-selected? i) (contains? contracts i))]
                                    [i (check-branch ctx i (map second (get contracts i)) #{})])))
            arities (mapv (fn [i]
                            (or (get contextual i)
                                (if (and (branch-selected? i)
                                         (not (and siblings (or expected finishing?) (contains? @siblings i))))
                                  (check-branch ctx i (map second (get contracts i)) #{})
                                  (callback-branch-shape ctx (nth bodies i)))))
                          indices)
            ft (with-meta {:t :fn :arities arities} {::t/dispatch positional? ::t/native-closure true})]
        (cond-> ft
          (and positional? (= 1 (count targets) (count shapes)) (nil? (first plans)) (not (:rest (first targets))))
          (vary-meta assoc ::callback-arity-error
                     [(count (:params (first targets))) (count (:params (first shapes)))]))))))

(defn- infer-callback* [ctx node expected options]
  (let [[prepared-node prepared-bodies] (::callback-bodies ctx)
        [lookup-callback collection-binding parameter-index evidence] (::callback-lookup-input ctx)
        [reducer padded-plan] (::padded-reducer ctx)
        padded-plan (when (identical? node reducer) padded-plan)
        prepared (when (identical? node prepared-node) prepared-bodies)
        node (callback-form ctx node)
        bodies (or (:bodies options) prepared (fn-bodies node))
        ctx (cond-> ctx
              prepared (dissoc ::callback-bodies)
              lookup-callback (dissoc ::callback-lookup-input)
              reducer (dissoc ::padded-reducer))
        targets (:arities expected)
        target (first targets)
        branch (first bodies)]
    (if (and (or padded-plan (::actual-call (meta expected)) (and parameter-index (identical? node lookup-callback)))
             (nil? options)
             (= 1 (count bodies) (count targets))
             (or (= :fn-lit (:op node)) (not= :sym (:op (second (:children node)))))
             (nil? (:rest branch)) (nil? (:rest target))
             (= (count (:fixed branch)) (count (:params target))))
      (let [index (or parameter-index 0)
            parameter (nth (:fixed branch) index nil)
            lookup-fact (when (and (identical? node lookup-callback)
                                    (or (= ::index-below-count evidence) (= (inc index) (count (:fixed branch))))
                                    (= :sym (:op parameter)) (empty? (:directives parameter))
                                    (not (env/tag-node parameter))
                                    ;; The indexed callback was checked for recur at its call site.
                                    (or (= ::index-below-count evidence)
                                        (not (source-contains? #(and (= :sym (:op %)) (= 'recur (:val %))) node))))
                           [collection-binding index (or evidence ::present-map-keys)])
            branch (cond-> branch
                     lookup-fact (assoc ::callback-lookup-fact lookup-fact)
                     padded-plan (assoc ::padded-reducer padded-plan))
            arity (infer-fn-branch (dissoc ctx :recur-target :load-time?) branch [target])]
        (with-meta {:t :fn :arities [arity]} {::t/dispatch true ::t/native-closure true}))
      (let [shape (infer-dispatched-callback ctx node expected bodies options)
            receiver (first (:fixed branch))]
        ;; Escaping and partially applied method functions need a fresh JVM
        ;; overload check once the remaining argument types become available.
        (if-let [method (when-not expected (::parse/memfn-method receiver))]
          (assoc-in shape [:arities 0 :deferred-call]
                    {:op :memfn :owner (env/hint-class (:file ctx) (env/tag-node receiver))
                     :method (munge (name method))})
          shape)))))

(defn- infer-callback [ctx node expected & [options]]
  (timings/measured :callback-inference (infer-callback* ctx node expected options)))

(defn- infer-fn [ctx node arg-types]
  (infer-callback ctx node (when arg-types (direct-callback-context (vec arg-types) false))))

(defn- same-type-metadata? [a b]
  ;; Structural equality of the types has already been established by the lookup.
  (or (identical? a b)
      (and (= (meta a) (meta b))
           (cond
             (map? a) (every? (fn [[k v]] (same-type-metadata? v (get b k))) a)
             (sequential? a) (every? true? (map same-type-metadata? a b))
             :else true))))

(defn- callback-analysis-context [ctx callback]
  (cond-> (callback-scope callback)
    (:quiet ctx) (assoc :quiet true)
    (:guards-disabled? ctx) (assoc :guards-disabled? true)
    (::opaque-root-redefs? ctx) (assoc ::opaque-root-redefs? true)))

(defn- infer-deferred-callback
  [analysis {:keys [node active? case-observations partial-callback? checked-branches] :as callback} expected]
  (binding [*case-observations* case-observations]
    (cond
      partial-callback?
      (let [[arity & others] (:arities expected)]
        (vswap! checked-branches conj 0)
        (infer (cond-> analysis
                 (and arity (empty? others) (not (:rest arity)) (not (:guards-disabled? analysis)))
                 (assoc ::partial-invocation [node (:params arity)]))
               node))
      active?
      (do (vreset! active? true)
          (try
            (infer-callback analysis node expected callback)
            (finally (vreset! active? false))))
      :else (infer-callback analysis node expected callback))))

(defn- force-callback [ctx {:keys [node types active? bodies] :as callback} expected]
  (let [analysis (callback-analysis-context ctx callback)
        cache-key [expected (boolean (:guards-disabled? analysis)) (boolean (::opaque-root-redefs? analysis))]
        entry (get @types cache-key)]
    (cond
      (and entry (same-type-metadata? expected (:expected entry)))
      (do (when-let [escapes (seq (:escapes entry))]
            (swap! *trust* (fn [trust] (reduce #(update %1 %2 inc) trust escapes))))
          (:type entry))

      (and active? @active?)
      (recursive-callback-type (callback-scope callback) bodies
                               (not-any? #(= :map (:op (:rest %))) bodies) nil)

      :else
      (let [quiet? (:quiet ctx)
            before @*trust*
            ty (record! analysis node (infer-deferred-callback analysis callback expected))]
        (when-not quiet?
          (let [after @*trust*
                escapes (when-not (identical? before after)
                          (filterv #(> (get after % 0) (get before % 0)) [:cast :any]))]
            ;; t/satisfies must see the same evidence on a cache hit.
            (swap! types assoc cache-key {:expected expected :type ty :escapes escapes})))
        ty))))

(defn- finish-callback! [ctx {:keys [bodies types checked-branches partial-callback?] :as callback}]
  (when (< (count @checked-branches) (if partial-callback? 1 (count bodies)))
    (if (empty? @types)
      (force-callback ctx callback nil)
      (infer-deferred-callback (callback-analysis-context ctx callback)
                               (assoc callback :finishing? true) nil))))

(declare ^:private report-case-observations!)

(defn- finish-callbacks! [ctx callbacks]
  (run! #(finish-callback! ctx %) callbacks)
  (when-not (:quiet ctx)
    (doseq [{:keys [case-observations owns-case-observations?]} callbacks
            :when owns-case-observations?]
      (report-case-observations! case-observations))))
