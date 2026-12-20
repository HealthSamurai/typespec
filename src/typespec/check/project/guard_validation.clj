(in-ns 'typespec.check)

(defn- guard-claim [env entry]
  (when-let [node (env/attr-get (get-in entry [:parts :attr]) :t/guard)]
    (let [raw (parse/node->data node)
          data (if (and (seq? raw) (= 'quote (first raw))) (second raw) raw)
          {:keys [type mode two-sided] :as contract}
          (if (map? data) data {:type data :mode :trusted})
          invalid (volatile! false)
          fail! (fn [& _] (vreset! invalid true))
          type-ctx (assoc (env/type-ctx (:pfile entry) fail!) :operator-error fail!)
          target (operators/normalize env (t/parse-type type-ctx type) fail!)
          valid? (and (#{:checked :trusted} mode) (contains? contract :type) (not @invalid)
                      (every? #{:type :mode :two-sided} (keys contract))
                      (or (nil? two-sided) (boolean? two-sided))
                      (not (and two-sided (= :trusted mode))))]
      {:node node :target target :mode mode :two-sided two-sided :valid? valid?})))

(defn- dynamic-definition? [entry]
  (or (some-> (env/attr-get (get-in entry [:parts :attr]) :dynamic) parse/node->data)
      (some (fn [node]
              (let [form (parse/node->data node)]
                (or (= :dynamic form) (and (map? form) (:dynamic form)))))
            (get-in entry [:parts :name :meta]))))

(defn- explicit-exit-test [ctx form]
  (let [head (proofs/stable-proof-head ctx form)
        conditional? (#{'clojure.core/if 'clojure.core/if-not} head)
        inverted? (#{'clojure.core/if-not 'clojure.core/when-not} head)]
    (when (and (or conditional? (#{'clojure.core/when 'clojure.core/when-not} head))
               (or (not= 'clojure.core/if-not head)
                   (proofs/stable-proof-var? (:env ctx) 'clojure.core/not)))
      (let [[_ test then else & extra] (:children form)
            throws? #(and (= 'clojure.core/throw (proofs/stable-proof-head ctx %))
                          (= 2 (count (:children %))))]
        (when (and test then (empty? extra) (or conditional? (nil? else)))
          (cond
            (throws? then) [test (if inverted? 0 1)]
            (and conditional? (throws? else)) [test (if inverted? 1 0)]))))))

(defn- normal-argument-projection [ctx argument-paths node]
  (when-let [{:keys [local path]} (stable-path ctx node)]
    (when (every? keyword? path)
      (when-let [source (get argument-paths local)]
        (update source :path into path)))))

(defn- normal-count-test [ctx head left right]
  (when (#{'clojure.core/= 'clojure.core/not= 'clojure.core/< 'clojure.core/<=
           'clojure.core/> 'clojure.core/>=} head)
    (let [operator (symbol (name head))
          [measured bound operator] (if (= 'clojure.core/count (proofs/stable-proof-head ctx left))
                                      [left right operator]
                                      [right left (get '{< > <= >= > < >= <=} operator operator)])
          [subject & extra] (args-of measured)
          size (:val bound)]
      (when (and (= 'clojure.core/count (proofs/stable-proof-head ctx measured))
                 subject (empty? extra) (literal-node? bound) (integer? size))
        [subject
         (if (#{'= 'not=} operator)
           [:count-equal size]
           [:count-less (if (#{'<= '>} operator) (inc' size) size)])
         (#{'not= '>= '>} operator)]))))

(defn- normal-namespace-test [ctx head left right]
  (when (#{'clojure.core/= 'clojure.core/not=} head)
    (let [[literal expression] (if (= :str (:op left)) [left right] [right left])]
      (when (and (literal-node? literal) (= :str (:op literal)))
        (when-let [subject (namespace-operand ctx expression)]
          [subject [:namespace-equal (:val literal)] (= 'clojure.core/not= head)])))))

(defn- normal-guard-check [ctx argument-paths form]
  (when-let [[test branch] (explicit-exit-test ctx form)]
    (let [[left right & extra] (args-of test)
          head (proofs/stable-proof-head ctx test)
          [subject plan invert?] (when (and left (empty? extra))
                                  (if right
                                    (or (normal-count-test ctx head left right)
                                        (normal-namespace-test ctx head left right))
                                    [left (guards/unary-type-test head)]))]
      (when plan
        (when-let [source (normal-argument-projection ctx argument-paths subject)]
          (assoc source :plan plan :branch (if invert? (- 1 branch) branch)))))))

(defn- normal-parameter-paths [pattern]
  (case (:op pattern)
    :sym [[(:val pattern) []]]
    :map (let [pairs (partition 2 (:children pattern))]
           (when (and (even? (count (:children pattern)))
                      (every? (fn [[k v]]
                                (and (= :kw (:op k))
                                     (if (= :as (:val k))
                                       (= :sym (:op v))
                                       (and (= "keys" (name (:val k))) (= :vector (:op v))
                                            (every? #(= :sym (:op %)) (:children v))))))
                              pairs)
                      (= (count (env/parameter-bindings pattern))
                         (count (set (env/parameter-bindings pattern)))))
             (cond-> (mapv (fn [[binding _ key]] [(symbol (name (:val binding))) [key]])
                           (map-binding-order pairs))
               (env/attr-get pattern :as) (conj [(:val (env/attr-get pattern :as)) []]))))
    nil))

(defn- normal-guard-let-scope [ctx argument-paths bindings]
  (when (= :vector (:op bindings))
    (let [nodes (vec (:children bindings))
          size (count nodes)]
      (when (even? size)
        (loop [index 0, scope ctx, paths argument-paths]
          (if (= index size)
            [scope paths]
            (let [pattern (nth nodes index)
                  init (nth nodes (inc index))]
              (when-let [source (when (= :sym (:op pattern))
                                  (normal-argument-projection scope paths init))]
                (recur (+ index 2)
                       (assoc-in scope [:locals (:val pattern)] t/unknown)
                       (assoc paths (:val pattern) source))))))))))

(defn- normal-guard-checks [ctx argument-paths body]
  (loop [ctx ctx paths argument-paths forms body remaining 8]
    (when (pos? remaining)
      (let [leading (first forms)]
        (if (= 'clojure.core/let (proofs/stable-proof-head ctx leading))
          (let [[_ bindings & inner] (:children leading)]
            (when-let [[scope aliases] (normal-guard-let-scope ctx paths bindings)]
              (recur scope aliases inner (dec remaining))))
          (into [] (comp (take remaining) (map #(normal-guard-check ctx paths %)) (take-while some?))
                forms))))))

(defn- compile-normal-guards [env]
  (into {}
        (keep (fn [[sym {:keys [pfile parts definition] :as entry}]]
                (when (and definition (not (:synthetic definition)) (empty? (:locals pfile))
                           (= 1 (count (:arities parts)) (get-in env [:root-definitions sym]))
                           (not (dynamic-definition? entry)) (proofs/stable-proof-var? env sym))
                  (let [{:keys [params body]} (first (:arities parts))
                        ctx {:env env :file pfile :locals {}}]
                    (when (#{'clojure.core/let 'clojure.core/if 'clojure.core/if-not
                             'clojure.core/when 'clojure.core/when-not}
                           (proofs/stable-proof-head ctx (first body)))
                      (let [{:keys [fixed rest]} (env/split-params params)
                            projections (mapv normal-parameter-paths fixed)
                            names (into [] (mapcat #(map first %)) projections)]
                        (when (and (nil? rest) (seq names) (every? some? projections) (apply distinct? names)
                                   (not (:pre (env/function-conditions params body))))
                          (let [ctx (assoc ctx :locals (zipmap names (repeat t/unknown)))
                                paths (reduce-kv (fn [paths index entries]
                                                   (reduce (fn [known [name path]]
                                                             (assoc known name {:index index :path path}))
                                                           paths entries))
                                                 {} projections)
                                checks (normal-guard-checks ctx paths body)]
                            (when (seq checks)
                              [sym {:arity (count fixed) :checks checks}])))))))))
        (:vars env)))

(defn- guard-domain [env type]
  (let [domain (guards/input-type type)]
    (if (#{:any :unknown} (:t (t/resolve-t env domain))) t/unknown domain)))

(defn- positional-guard-plan [compiler pattern body]
  (let [positions (:children pattern)
        names (mapv :val positions)]
    (when (and (= :vector (:op pattern)) (<= 1 (count positions) 8)
               (every? #(and (= :sym (:op %)) (not= '& (:val %))
                             (empty? (:directives %)) (not (env/tag-node %))) positions)
               (apply distinct? names))
      (let [plans (into [] (keep-indexed (fn [index plan]
                                          (when (guards/useful? plan) [:position index plan])))
                        (guards/compile-projections compiler names body))]
        (when (seq plans) [:and plans])))))

(defn- guard-candidate [env [sym entry]]
  (when-let [definition (:definition entry)]
    (let [claim (guard-claim env entry)
          parts (:arities (:parts entry))
          {:keys [params body]} (first parts)]
      ;; An inferred guard needs the final expression to test or return a parameter.
      (when (or claim (#{:sym :list} (:op (last body))))
        (let [{:keys [fixed rest]} (env/split-params params)
              arities (:arities (:type entry))
              first-arity (first arities)
              inputs (:params first-arity)
              fixed? (and (= 1 (count parts)) (= 1 (count arities)) (= (count fixed) (count inputs))
                          (nil? rest)
                          (not (:rest first-arity)) (not (:kwargs first-arity)))
              simple? (every? #(= :sym (:op %)) fixed)
              unary? (and fixed? (= 1 (count fixed)))
              stable? (and (= 1 (get (:root-definitions env) sym))
                           (not (dynamic-definition? entry)))
              projected? (and (not claim) fixed? simple? (<= 2 (count fixed) 4))
              ctx {:env env :file (:pfile entry) :locals {}}
              compiler (when (and stable? (or unary? projected?)) (guard-compiler ctx))
              params (when compiler (mapv :val fixed))
              plan (when (and compiler unary?)
                     (if simple?
                       (guards/compile-body compiler params body)
                       (when-not claim (positional-guard-plan compiler (first fixed) body))))
              useful-plan? (and plan (not= :trusted (:mode claim)) (guards/useful? plan))
              projections (when (and compiler projected?)
                            (into (sorted-map)
                                  (keep-indexed (fn [i plan]
                                                  (when (guards/useful? plan)
                                                    [i {:mode :checked :plan plan
                                                        :domain (guard-domain env (nth inputs i))}])))
                                  (guards/compile-projections compiler params body)))]
          (when (or claim useful-plan? (seq projections))
            [sym {:claim claim :entry entry :definition definition :ctx ctx
                  :unary? (and unary? (or simple? (some? plan))) :stable? stable?
                  :domain (when unary? (guard-domain env (first inputs))) :plan plan
                  :useful-plan? useful-plan? :arity (count inputs) :projections (not-empty projections)}]))))))

(defn- guard-body-valid? [ctx definition opts checked-summaries]
  (binding [*guard-validation* true *diags* (atom []) *types* nil *ignores* (atom []) *rets* (atom {})
            *trust* (atom {:cast 0 :any 0 :ignore 0})]
    (check-defn (-> ctx (assoc :opts (assoc opts :strict false)) (assoc-in [:env :guards] checked-summaries)) definition)
    (not-any? #(= :error (:severity %)) @*diags*)))

(defn- worker-result [^Future worker]
  (try (.get worker)
       (catch ExecutionException e (throw (.getCause e)))))

(defn- candidate-dependencies [{:keys [claim projections plan]}]
  (when (not= :trusted (:mode claim))
    (if projections
      (guards/dependencies plan (map :plan (vals projections)))
      (guards/dependencies plan))))

(defn- prior-guard-table [tasks checked-only?]
  ;; Only earlier visits can contribute. A lookup waits for the one proof it
  ;; needs, even when other earlier bodies are still running.
  (let [lookup (fn [sym absent]
                 (if-let [task (get tasks sym)]
                   (let [summary (:summary (worker-result task))]
                     (if (and summary (or (not checked-only?) (= :checked (:mode summary))))
                       summary absent))
                   absent))]
    (reify clojure.lang.ILookup
      (valAt [_ sym] (lookup sym nil))
      (valAt [_ sym absent] (lookup sym absent)))))

(defn- guard-rejection [candidate code message reason]
  (when-let [node (get-in candidate [:claim :node])]
    {:diagnostic {:code code :severity :error :file (get-in candidate [:entry :file])
                  :pos (:pos node) :message message :reasons #{reason}}}))

(defn- prove-guard [env candidate prior valid?]
  (let [{:keys [claim arity projections domain plan]} candidate
        {:keys [target two-sided]} claim]
    (cond
      (not valid?)
      (let [leading (into (sorted-map)
                          (keep (fn [[i projection]]
                                  (when-let [prefix (guards/leading-truth-projection projection)]
                                    [i prefix])))
                          projections)]
        (if (seq leading)
          {:summary {:mode :checked :arity arity :projections leading}}
          (guard-rejection candidate "TSP250-03" "guard body has type errors" :body-errors)))

      projections {:summary {:mode :checked :arity arity :projections projections}}

      :else
      (let [proof-env (assoc env :guards (prior-guard-table prior false))
            [yes no] (guards/split proof-env plan domain)]
        (cond
          (and claim (or (= t/never yes) (not (guards/proves? proof-env yes target))))
          (guard-rejection candidate "TSP250-01" (str "truthy result does not prove " (t/show target)) :truthy)
          (and two-sided (not= t/never no) (not= t/never (second (guards/split proof-env plan target))))
          (guard-rejection candidate "TSP250-02" (str "falsy result does not exclude " (t/show target)) :falsy)
          :else {:summary (cond-> {:mode :checked :domain domain :plan plan :truthy yes :falsy no}
                            claim (assoc :target target))})))))

(defn- evaluate-guard [env opts previous candidate prior issue]
  (case issue
    :invalid (guard-rejection candidate "TSP250-03" "invalid guard declaration or unsupported parameter list" :invalid-guard)
    :unstable (guard-rejection candidate "TSP250-03" "guard Var can have a different definition" :unstable-var)
    :trusted {:summary {:mode :trusted :domain (:domain candidate) :target (get-in candidate [:claim :target])}}
    (:recursive :limit :unsupported-body)
    (guard-rejection candidate "TSP250-03" "guard body cannot provide checked facts" issue)
    (let [valid? (if (boolean? previous)
                   previous
                   (guard-body-valid? (:ctx candidate) (:definition candidate) opts (prior-guard-table prior true)))]
      (assoc (prove-guard env candidate prior valid?) :valid? valid?))))

(defn- solve-guards [env opts cache candidates ^ExecutorService pool]
  (let [tasks (volatile! {})
        issues (volatile! {})
        order (java.util.ArrayList.)]
    (letfn [(visit [sym path]
              (cond
                (path sym) :recursive
                (>= (count path) 64) :limit
                (contains? @tasks sym) (get @issues sym)
                :else
                (when-let [{:keys [claim unary? stable? useful-plan? projections] :as candidate} (get candidates sym)]
                  (let [path (conj path sym)
                        dependency-error (some #(#{:recursive :limit} (visit % path))
                                               (sort (candidate-dependencies candidate)))
                        issue (cond
                                (or (and claim (not (:valid? claim))) (not (or unary? projections))) :invalid
                                (not stable?) :unstable
                                (= :trusted (:mode claim)) :trusted
                                dependency-error dependency-error
                                (not (or projections useful-plan?)) :unsupported-body)
                        prior @tasks
                        previous (get (:previous-guard-results cache) sym)
                        task (FutureTask. ^Callable (bound-fn [] (evaluate-guard env opts previous candidate prior issue)))]
                    (if pool (.execute pool task) (.run task))
                    (vswap! tasks assoc sym task)
                    (when issue (vswap! issues assoc sym issue))
                    (.add order sym)
                    issue))))]
      (run! #(visit % #{}) (sort (keys candidates)))
      (reduce (fn [result sym]
                (let [{:keys [diagnostic summary valid?]} (worker-result (get @tasks sym))]
                  (cond-> result
                    diagnostic (update :diagnostics conj diagnostic)
                    summary (assoc-in [:guards sym] summary)
                    (and cache (boolean? valid?)) (assoc-in [:validation-results sym] valid?))))
              (cond-> {:guards {} :diagnostics []} cache (assoc :validation-results (sorted-map)))
              order))))

(defn- compile-guards [env opts cache]
  (let [candidates (into {} (keep #(guard-candidate env %)) (:vars env))
        pool (when (and (::parallel-bodies opts) (nil? cache) (>= (count candidates) 128))
               (Executors/newFixedThreadPool (min 8 (.availableProcessors (Runtime/getRuntime)))))]
    (try (solve-guards env opts cache candidates pool)
         (finally (when pool (.shutdownNow pool))))))
