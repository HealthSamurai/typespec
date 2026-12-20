(in-ns 'typespec.check)

(defn- test-source? [file ns]
  (or (re-find #"(?:^|[/\\])tests?[/\\]|[-_]tests?\.clj[cs]?$" (str file))
      (re-find #"(?:^|[.-])tests?$" (str ns))))

(defn- visit-source-forms! [file env opts visit!]
  (binding [t/*cur-ns* (:ns file)]
    (let [ctx {:env env :file (env/with-source-class-imports file (:source-class-imports env))
               :opts opts :locals {} :load-time? true ::test-code (contains? (::test-files env) (:file file))}
          {:keys [row col] :as position} *observed-position*
          namespace-pos (when (or (contains? (get-in env [:ns-defs (:ns file)]) 'ns)
                                  (not= 'ns (t/core-name file 'ns)))
                          (::parse/namespace-declaration file))
          ;; Branch evidence belongs to the top-level form the cursor is in.
          without-evidence (when (and position (::capture-refinements opts))
                             (update ctx :opts dissoc ::capture-refinements))]
      (doseq [{:keys [pos] :as form} (:forms file)]
        (cancellation/checkpoint!)
        (let [form (if (and namespace-pos (= namespace-pos pos))
                     ;; This declaration runs before its own refer-clojure changes.
                     (assoc-in form [:children 0 :val] 'clojure.core/ns)
                     form)]
          (visit! (if (and without-evidence pos (not (position-covers? pos row col))) without-evidence ctx) form))))))

(defn- check-source-file! [file env opts]
  (visit-source-forms! file env opts
                       (if timings/*slow-forms*
                         #(timings/measure-form :sequential infer %1 %2)
                         infer)))

(defn- source-chunks [file env opts]
  (let [forms (java.util.ArrayList.)]
    (visit-source-forms! file env opts #(.add forms [%1 %2]))
    (partition-all 12 forms)))

(defn- preview-source-chunk [chunk prefix]
  (binding [*rets* (atom prefix) *batch-returns* prefix *ignores* (atom [])
            t/*cur-ns* (get-in (ffirst chunk) [:file :ns])]
    (mapv (fn [[ctx form]]
            (cancellation/checkpoint!)
            (binding [*return-events* (java.util.ArrayList.) *diags* (atom [])
                      *trust* (atom {:cast 0 :any 0 :ignore 0})]
              (timings/measure-form :parallel infer ctx form)
              [ctx form *return-events* @*diags* (::escape-sites @*trust*)]))
          chunk)))

(defn- publish-chunk! [worker fallback-count]
  (doseq [[ctx form events diagnostics escapes] (timings/timed :body-await (worker-result worker))]
    (if-let [returns (replay-return-events @*rets* events)]
      (do (reset! *rets* returns)
          (swap! *diags* into diagnostics)
          (when (seq escapes)
            (swap! *trust* update ::escape-sites #(merge-with into % escapes))))
      ;; A different recursive return or an observable cache miss needs the
      ;; original sequential context for just this form.
      (let [returns (atom @*rets*)]
        (vswap! fallback-count inc)
        ;; Workers can start during the retry. Publish only after recursive
        ;; provisional returns have been replaced by their final values.
        (binding [*rets* returns t/*cur-ns* (get-in ctx [:file :ns])]
          (timings/timed :body-retry (timings/measure-form :retry infer ctx form)))
        (reset! *rets* @returns)))))

(defn- check-files-parallel! [files env opts-for]
  (let [threads (min 8 (.availableProcessors (Runtime/getRuntime)))
        pool (Executors/newFixedThreadPool threads)
        window (* 8 threads)
        pending (ArrayDeque.)
        published *rets*
        return-waits (IdentityHashMap.)
        fallback-count (volatile! 0)]
    (try
      (doseq [file files, chunk (source-chunks file env (opts-for file))]
        (when (= window (.size pending))
          (publish-chunk! (.removeFirst pending) fallback-count))
        (let [^Callable task (bound-fn []
                                (binding [*return-waits* return-waits]
                                  (let [started (timings/start)
                                        result (preview-source-chunk chunk @published)]
                                    (timings/body-chunk! started)
                                    result)))]
          (.addLast pending (.submit pool task))))
      (doseq [worker pending] (publish-chunk! worker fallback-count))
      (when timings/*stats* (timings/counts! {:sequential-fallback-forms @fallback-count :body-workers threads}))
      (when (Boolean/getBoolean "typespec.profile")
        (binding [*out* *err*] (println "Sequential fallback forms:" @fallback-count)))
      (finally (.shutdownNow pool)))))

(def ^:private expression-operators
  '#{+ - * / inc dec max min quot rem mod = not= < <= > >= str subs name namespace
     first second last rest next seq count empty? not-empty nth get get-in contains?
     vector list hash-map hash-set assoc dissoc conj disj cons concat into vec set
     boolean not some? nil? integer? number? string? keyword? symbol? map? vector? set?})

(declare ^:private standalone-expression?)

(defn- plain-editor-node? [node]
  (and (empty? (:directives node)) (empty? (:meta node))))

(defn- editor-binding-names [binding]
  ;; Accept only flat patterns without executable defaults or metadata.
  (letfn [(local? [node]
            (and (= :sym (:op node)) (simple-symbol? (:val node))
                 (not= '& (:val node)) (plain-editor-node? node)))
          (names [v]
            (when (and (= :vector (:op v)) (plain-editor-node? v) (every? local? (:children v)))
              (mapv :val (:children v))))]
    (case (:op binding)
      :sym (when (local? binding) [(:val binding)])
      :vector (names binding)
      :map (let [[k v] (:children binding)]
             (when (and (= 2 (count (:children binding))) (= :keys (:val k))
                        (plain-editor-node? binding) (plain-editor-node? k))
               (names v)))
      nil)))

(defn- standalone-let? [ctx [bindings & body] depth]
  (when (and (= :vector (:op bindings)) (plain-editor-node? bindings)
             (even? (count (:children bindings))) (seq body))
    ;; A binding can shadow a core operator only after its initializer.
    (loop [scope ctx, remaining (seq (:children bindings))]
      (if remaining
        (when-let [names (editor-binding-names (first remaining))]
          (when (standalone-expression? scope (second remaining) depth)
            (recur (update scope :locals into (zipmap names (repeat t/unknown))) (nnext remaining))))
        (every? #(standalone-expression? scope % depth) body)))))

(defn- standalone-expression? [ctx form depth]
  ;; These expressions cannot introduce declarations, expand user macros
  ;; or rebind Vars. Require plain syntax even inside literal collections.
  (and (pos? depth) (plain-editor-node? form)
       (case (:op form)
         (:str :kw :num :bool :nil) true
         :sym (contains? (:locals ctx) (:val form))
         (:map :vector :set) (every? #(standalone-expression? ctx % (dec depth)) (:children form))
         :list (let [[head & args] (:children form)
                     op (proofs/stable-proof-head ctx form)]
                 (and (plain-editor-node? head)
                      (not (contains? (:macros (:env ctx)) op))
                      (if (= 'clojure.core/let op)
                        (standalone-let? ctx args (dec depth))
                        (and (or (and (= :kw (:op head)) (literal-node? head))
                                 (and op (= "clojure.core" (namespace op))
                                      (expression-operators (symbol (name op)))))
                             (every? #(standalone-expression? ctx % (dec depth)) args)))))
         false)))

(defn- fixed-editor-signature [{:keys [env file] :as ctx} form]
  ;; A checked body still produces local errors. Its callers observe
  ;; the declared primitive return unless it exports an additional proof.
  (when (and (= :list (:op form))
             (#{'clojure.core/defn 'clojure.core/defn-} (proofs/stable-proof-head ctx form)))
    (let [[_ name-node] (:children form)
          name (:val name-node)
          sym (when (simple-symbol? name) (symbol (str (:ns file)) (str name)))
          entry (get (:vars env) sym)
          [{:keys [params body]} & more] (get-in entry [:parts :arities])
          expression (first body)
          args (:children params)]
      (when (and (identical? form (:definition entry)) (:complete? entry)
                 (#{:sig :fdef} (:source entry)) (not (dynamic-definition? entry))
                 (proofs/stable-proof-var? env sym) (= 1 (get (:root-definitions env) sym))
                 (= 1 (count (get-in entry [:type :arities])))
                 (= :prim (get-in entry [:type :arities 0 :ret :t]))
                 (empty? more) (= 1 (count body)) (identical? expression (peek (:children form)))
                 (every? #(and (= :sym (:op %)) (not= '& (:val %))) args)
                 (not (get (:normal-guards env) sym)) (not (guard-candidate env [sym entry])))
        (let [local (assoc ctx :locals (zipmap (map :val args) (repeat t/unknown)))]
          (when (and (standalone-expression? local expression 24)
                     (not (#{'assoc 'dissoc '->} (proofs/builtin-head local expression))))
            {:contract (:type entry) :header (pop (:children form))
             :start (select-keys (:pos form) [:row :col])}))))))

(defn- editor-guard-input [env file]
  ;; Only trailing expressions without declarations, macro calls or Var
  ;; changes are irrelevant to guard proofs. Keep every definition intact.
  (let [ctx {:env env :file file :locals {}}]
    (loop [forms (:forms file)]
      (if (and (seq forms) (standalone-expression? ctx (peek forms) 24))
        (recur (pop forms))
        (assoc file :forms forms)))))

(defn- previous-guards [{:keys [key source previous]}]
  (when (and (:guard-result previous) (= key (:key previous))
             (same-return? source (:guard-input previous)))
    (:guard-result previous)))

(defn- body-prefix [{:keys [guards-only? source key result] :as prefix} guard-result]
  ;; A large project can have very few files before the cursor. Reuse
  ;; the project proofs even when there is no body prefix to retain.
  (let [proofs (when (and (<= (count (:guards guard-result)) 4096)
                          (<= (count (:diagnostics guard-result)) 1024))
                 guard-result)]
    (if guards-only?
      (do
        (when proofs (vreset! result {:key key :guard-input source :guard-result proofs}))
        nil)
      (assoc prefix :guard-result proofs))))

(defn- check-prefix! [files env opts-for {:keys [key source previous result guard-result]}]
  ;; Body replay can additionally ignore a change behind a fixed signature.
  ;; Compare declaration positions, private inputs and multimethod results.
  (let [ctx {:env env :file source :locals {}}
        declarations (update source :forms #(mapv (fn [form] (or (fixed-editor-signature ctx form) form)) %))
        proof {:guard-result guard-result :guard-input (when guard-result source)}
        private-inputs (::private-argument-inputs env)
        start (count @*diags*)
        initial [@*rets* @*trust*]]
    (if (and (= key (:key previous))
             (same-return? declarations (:declarations previous))
             (same-return? initial (:initial previous))
             (same-return? private-inputs (:private-inputs previous)))
      (do
        (reset! *rets* (:returns previous))
        (swap! *diags* into (:diagnostics previous))
        (reset! *trust* (:trust previous))
        (vreset! result (merge previous proof)))
      (do
        (check-files-parallel! files env opts-for)
        (when (and (<= (count @*rets*) 8192) (<= (count @*diags*) 12000))
          (vreset! result (assoc proof :key key :declarations declarations :initial initial
                                 :private-inputs private-inputs :returns @*rets*
                                 :diagnostics (subvec @*diags* start)
                                 :trust @*trust*)))))))

(defn- check-editor-prefix! [files env scoped-opts target state]
  ;; Earlier bodies can publish inferred returns used by the selected form.
  ;; Replay those in source order before enabling observations on the caller.
  (let [prefix (take-while #(not= target (:file %)) files)]
    (if (<= 32 (count prefix))
      (do
        (binding [*types* nil *definitions* nil *callables* nil *key-sources* nil
                  *parallel-special-dispatch* true]
          (let [opts-for #(-> (scoped-opts %)
                              (dissoc ::capture-refinements)
                              (assoc ::parallel-bodies true))]
            (if (and state (= target (get-in state [:source :file])))
              (check-prefix! prefix env opts-for state)
              (check-files-parallel! prefix env opts-for))))
        (drop (count prefix) files))
      files)))

(defn- check-with-cache! [file env opts key previous cache]
  (if (and (= key (:key previous)) (vector? (:diagnostics previous)) (map? (:escapes previous)))
    (do (swap! *diags* into (:diagnostics previous))
        (swap! *trust* update ::escape-sites #(merge-with into % (:escapes previous)))
        (vswap! cache update :reused inc)
        (vswap! cache assoc-in [:entries (:file file)] previous))
    (let [start (count @*diags*)
          prior (::escape-sites @*trust*)]
      (check-source-file! file env opts)
      (let [escapes (into {}
                          (keep (fn [[kind sites]]
                                  (let [added (set/difference sites (get prior kind #{}))]
                                    (when (seq added) [kind added]))))
                          (::escape-sites @*trust*))]
        (vswap! cache assoc-in [:entries (:file file)]
                {:key key :diagnostics (subvec @*diags* start) :escapes escapes})))))
