(in-ns 'typespec.check)

(defn- private-argument-site [ctx reference inputs supported-arities]
  (let [env (:env ctx) file (:file ctx)
        target (when (and (= :sym (:op reference)) (empty? (:directives reference))
                          (not (env/tag-node reference)) (not (contains? (:locals ctx) (:val reference))))
                 (qualified-var file (:val reference)))
        entry (get-in env [:vars target])
        [{:keys [params]} & other] (get-in entry [:parts :arities])
        {:keys [fixed rest]} (env/split-params params)]
    (when (and target (seq inputs) (:private? entry) (= (:file file) (get-in entry [:pfile :file]))
               (= :hints (:source entry)) (not (:sidecar? entry))
               (proofs/stable-proof-var? env target) (= 1 (get-in env [:root-definitions target]))
               (empty? other)
               ;; Direct calls supply an argument count. Indirect uses
               ;; (e.g. protocol implementations) only prove fixed arities.
               (if (integer? supported-arities)
                 (if rest (<= (count fixed) supported-arities) (= (count fixed) supported-arities))
                 (and (nil? rest) (contains? supported-arities (count fixed))))
               (every? #(= :sym (:op (get fixed %))) (keys inputs))
               (:pos reference))
      [target [[(:file file) (:pos reference)] inputs]])))

(defn- private-extension-sites [ctx form]
  (when (= 'clojure.core/extend (proofs/stable-proof-head ctx form))
    (let [[target & groups] (args-of form)
          receiver (case (:op target)
                     :nil (when (literal-node? target) t/nil-t)
                     :sym (when-let [class (class-symbol-name ctx target)]
                            (when (t/load-class class) (annotated-java-type class :non-null nil)))
                     nil)]
      (when (and receiver (even? (count groups)))
        (for [[form method-map] (partition 2 groups)
              :let [protocol (stable-protocol-name ctx form)]
              :when protocol
              [key implementation] (literal-extension-methods method-map)
              :let [method (get-in ctx [:env :protocols protocol (symbol (name (:val key)))])
                    site (private-argument-site ctx implementation {0 receiver} (set (:arities method)))]
              :when site]
          site)))))

(defn- nil-guarded-argument-site [ctx {:keys [params body]}]
  (let [tail (last body)]
    (when (= 'clojure.core/cond (proofs/stable-proof-head ctx tail))
      (let [clauses (args-of tail)
            nil-test (first clauses)
            condition (nth clauses (- (count clauses) 2) nil)
            call (peek clauses)
            [checked & extra] (args-of nil-test)
            [reference input] (:children call)
            parameters (set (env/parameter-bindings params))
            body-ctx (assoc ctx :locals (zipmap parameters (repeat t/unknown)))]
        (when (and (<= 4 (count clauses)) (even? (count clauses))
                   (literal-node? condition) (:val condition)
                   (= 'clojure.core/nil? (proofs/stable-proof-head body-ctx nil-test))
                   (= :sym (:op checked) (:op input)) (empty? extra)
                   (contains? parameters (:val checked)) (= (:val checked) (:val input))
                   (every? #(and (empty? (:directives %)) (not (env/tag-node %))) [call checked input])
                   (= :list (:op call)))
          (private-argument-site body-ctx reference {0 t/some-t} #{(count (args-of call))}))))))

(defn- plain-proof-symbol [node]
  (when (and (= :sym (:op node)) (empty? (:directives node)) (not (env/tag-node node)))
    (:val node)))

(defn- symbol-occurrences [node sym]
  (filter #(and (= :sym (:op %)) (= sym (:val %))) (tree-seq :children :children node)))

(defn- matcher-read-only? [ctx body parameter]
  (let [sym (:val parameter)]
    (letfn [(safe-positions [ctx form]
              (let [op (proofs/stable-proof-head ctx form)
                    args (args-of form)]
                (case op
                  clojure.core/.group
                  (let [[receiver & positions] args]
                    (when (and (= sym (plain-proof-symbol receiver)) (< (count positions) 2))
                      [(:pos receiver)]))
                  clojure.core/let
                  (let [[bindings & forms] args]
                    (when (= :vector (:op bindings))
                      (let [pairs (partition 2 (:children bindings))
                            [scope used] (reduce (fn [[scope used] [binding init]]
                                                   [(update scope :locals into
                                                            (map #(vector % t/unknown) (env/parameter-bindings binding)))
                                                    (into used (safe-positions scope init))])
                                                 [ctx []] pairs)]
                        (into used (mapcat #(safe-positions scope %)) forms))))
                  (clojure.core/if clojure.core/when clojure.core/do)
                  (mapcat #(safe-positions ctx %) args)
                  (cond
                    (#{:set :vector :map} (:op form)) (mapcat #(safe-positions ctx %) (:children form))
                    (and (= "clojure.core" (some-> op namespace))
                         (.startsWith ^String (name op) ".") (not (#{'clojure.core/. 'clojure.core/..} op)))
                    (mapcat #(safe-positions ctx %) args)))))]
      (let [occurrences (mapcat #(symbol-occurrences % sym) body)]
        (and (seq occurrences) (every? :pos occurrences)
             (= (mapv :pos occurrences) (vec (mapcat #(safe-positions ctx %) body))))))))

(defn- fresh-regex-pattern [ctx init]
  (let [[_ pattern value & more] (:children init)
        env (:env ctx)]
    (when (and (#{'clojure.core/.matcher 'clojure.core/re-matcher} (proofs/stable-proof-head ctx init))
               value (empty? more) (empty? (:directives pattern)) (not (env/tag-node pattern)))
      (let [literal (case (:op pattern)
                      :regex pattern
                      :sym (when-let [sym (proofs/guard-symbol ctx pattern)]
                             (get-in (env/stable-var-initializer env sym) [:regex-initializer :node]))
                      nil)]
        (when (= :regex (:op literal))
          (regex/capture-facts (:pattern literal)))))))

(defn- matched-private-argument-site [ctx let-node targets]
  (let [[bindings branch & others] (args-of let-node)
        [pattern init] (take-last 2 (:children bindings))
        local (plain-proof-symbol pattern)
        [test positive] (args-of branch)
        [_ receiver & extra] (:children test)
        [reference & args] (:children positive)
        sym (plain-proof-symbol reference)
        target (when (and sym (not (contains? (:locals ctx) sym))) (qualified-var (:file ctx) sym))]
    (when (and (= :vector (:op bindings)) (even? (count (:children bindings))) (empty? others)
               local (contains? targets target)
               (#{'clojure.core/if 'clojure.core/when} (proofs/stable-proof-head ctx branch))
               (= 'clojure.core/.matches (proofs/stable-proof-head ctx test))
               (= local (plain-proof-symbol receiver)) (empty? extra) (= :list (:op positive))
               (not-any? #{sym} (env/parameter-bindings bindings))
               (empty? (:directives positive)) (not (env/tag-node positive)))
      (let [outer-patterns (map first (partition 2 (drop-last 2 (:children bindings))))
            outer-locals (mapcat env/parameter-bindings outer-patterns)
            init-ctx (update ctx :locals into (map #(vector % t/unknown) outer-locals))
            [use & others] (symbol-occurrences positive local)
            index (when (and use (empty? others)) (first (keep-indexed #(when (identical? %2 use) %1) args)))
            entry (get-in ctx [:env :vars target])
            {{:keys [params body]} 0} (get-in entry [:parts :arities])
            target-param (get (:fixed (env/split-params params)) index)
            target-ctx (assoc ctx :file (:pfile entry)
                                  :locals (zipmap (env/parameter-bindings params) (repeat t/unknown)))]
        (when (and index (= :sym (:op target-param))
                   (= "java.util.regex.Matcher" (:name (get-in entry [:type :arities 0 :params index])))
                   (matcher-read-only? target-ctx body target-param))
          (when-let [groups (:regex-required-groups (fresh-regex-pattern init-ctx init))]
            (let [type (assoc (annotated-java-type "java.util.regex.Matcher" :non-null nil)
                              :matched-regex-groups (conj groups 0))]
              (private-argument-site ctx reference {index type} #{(count args)}))))))))

(defn- collected-argument [ctx node]
  ;; A fresh persistent destination gives seq guards a countable shape.
  ;; Neither the source nor a mapping transducer guarantees a lower bound.
  (let [[dest xf :as args] (args-of node)]
    (when (and (= 'clojure.core/into (proofs/stable-proof-head ctx node))
               (#{:set :vector} (:op dest)) (empty? (:children dest))
               (empty? (:directives dest)) (not (env/tag-node dest))
               (or (= 2 (count args))
                   (and (= 3 (count args)) (= 'clojure.core/map (proofs/stable-proof-head ctx xf))
                        (= 1 (count (args-of xf))))))
      (coll-of (:op dest) t/unknown))))

(defn- forwarded-keyword-enum [ctx arg]
  (when-let [ty (get-in ctx [::forwarded-arguments (:val arg)])]
    (when (every? #(and (= :lit (:t %)) (keyword? (:val %))) (t/members (:env ctx) ty))
      ty)))

(defn- forwarded-sequence [ctx arg]
  (when-let [ty (get-in ctx [::forwarded-arguments (:val arg)])]
    (when (every? #(and (= :coll (:t %)) (#{:seq :sequential :vector} (:kind %))
                        (not (:platform %)) (not (t/assumption %)))
                  (t/members (:env ctx) ty))
      ty)))

(defn- positive-width-input [ctx arg]
  ;; Carry only the property needed for partitioning. Different callers may
  ;; supply unrelated constants, and any unproved use invalidates the fact.
  (let [sym (:val arg)
        type (case (:op arg)
               :num (when (literal-node? arg) (t/lit sym))
               :sym (if (contains? (:locals ctx) sym)
                      (get-in ctx [::forwarded-arguments sym])
                      (when-let [root (proofs/guard-symbol ctx arg)]
                        (let [init (env/stable-var-initializer (:env ctx) root)]
                          (or (:literal-root init) (get-in init [:constant :type])))))
               nil)]
    (when (and type (not (t/assumption type))
               (some-> (fixed-integer-bounds ctx type) first pos?))
      (t/fixed-int-range 1 (inc' Long/MAX_VALUE)))))

(defn- private-lexical-argument-sites [ctx params body targets]
  ;; Follow executed bodies of known forms. References under other forms
  ;; still count in the source census, so they can invalidate the proof.
  (let [budget (volatile! 256)
        declare-local (fn [ctx sym] (-> ctx (assoc-in [:locals sym] t/unknown)
                                         (update ::array-arguments dissoc sym)
                                         (update ::forwarded-arguments dissoc sym)))]
    (letfn [(allocated-array [ctx node]
              (when (and (= :list (:op node)) (= 1 (count (args-of node))))
                (when-let [operator (proofs/stable-proof-head ctx node)]
                  (when (= "clojure.core" (namespace operator))
                    (when-let [class (builtins/array-constructors (symbol (name operator)))]
                      (assoc (annotated-java-type class :non-null nil) :exact-array? true))))))
            (visit-bindings [ctx bindings allocate?]
              ;; Each initializer runs before its own name shadows a Var.
              (reduce (fn [[scope sites] [pattern init]]
                        (let [sites (into sites (visit scope init))
                              array (when (and allocate? (= :sym (:op pattern)))
                                      (allocated-array scope init))
                              scope (reduce declare-local scope (env/parameter-bindings pattern))]
                          [(cond-> scope array (assoc-in [::array-arguments (:val pattern)] array)) sites]))
                      [ctx []] (partition 2 (:children bindings))))
            (visit [ctx node]
              (when (and (= :list (:op node)) (not (neg? (vswap! budget dec)))
                         (empty? (:directives node)) (not (env/tag-node node)))
                (let [[reference & args] (:children node)
                      op (proofs/stable-proof-head ctx node)
                      target (when (and (= :sym (:op reference)) (not (contains? (:locals ctx) (:val reference))))
                               (qualified-var (:file ctx) (:val reference)))]
                  (if (contains? targets target)
                    (let [purpose (get targets target)
                          inputs (into {} (keep-indexed (fn [index arg]
                                                          (when (and (empty? (:directives arg)) (not (env/tag-node arg)))
                                                            (if (contains? (:widths purpose) index)
                                                              (when-let [width (positive-width-input ctx arg)] [index width])
                                                              (case (:op arg)
                                                                :sym (when-let [type (or (get-in ctx [::array-arguments (:val arg)])
                                                                                         (when (contains? (:partition-sources purpose) index)
                                                                                           (forwarded-sequence ctx arg))
                                                                                         (when (contains? (:keywords purpose) index)
                                                                                           (forwarded-keyword-enum ctx arg)))]
                                                                       [index type])
                                                                :kw (when (and (or (contains? (:dispatch purpose) index)
                                                                                   (contains? (:named purpose) index))
                                                                               (literal-node? arg))
                                                                      [index (t/lit (:val arg))])
                                                                (:quote :list)
                                                                (cond
                                                                  (contains? (:named purpose) index)
                                                                  (when-let [sym (plain-proof-symbol (parse/quoted-node arg))]
                                                                    [index (t/lit sym)])
                                                                  (and (= :sequence purpose) (zero? index) (= :list (:op arg)))
                                                                  (when-let [type (collected-argument ctx arg)]
                                                                    [index type]))
                                                                :vector (when (and (= :reduction purpose) (zero? index) (seq (:children arg)))
                                                                          [index {:t :coll :kind :vector :of t/unknown :min-count 1}])
                                                                nil)))))
                                       args)]
                      (when-let [site (private-argument-site ctx reference inputs (count args))] [site]))
                    (case op
                      (clojure.core/let clojure.core/loop)
                      (let [[scope sites] (visit-bindings ctx (first args) (= 'clojure.core/let op))]
                        (cond->> (concat sites (mapcat #(visit scope %) (next args)))
                          (= 'clojure.core/let op) (concat (when-let [site (matched-private-argument-site ctx node targets)] [site]))))
                      clojure.core/letfn
                      (let [scope (reduce declare-local ctx (keep (comp :val first :children) (:children (first args))))]
                        (mapcat #(visit scope %) (next args)))
                      (clojure.core/if clojure.core/when clojure.core/when-not)
                      (mapcat #(visit ctx %) (next args))
                      clojure.core/cond (mapcat #(visit ctx %) (take-nth 2 (next args)))
                      (clojure.core/when-let clojure.core/when-some clojure.core/if-let clojure.core/if-some)
                      (when (= 2 (count (:children (first args))))
                        (let [scope (reduce declare-local ctx (env/parameter-bindings (first (:children (first args)))))]
                          (if (#{'clojure.core/if-let 'clojure.core/if-some} op)
                            (concat (visit scope (second args)) (visit ctx (nth args 2 nil)))
                            (mapcat #(visit scope %) (next args)))))
                      (clojure.core/do clojure.core/recur clojure.core/int clojure.core/long clojure.core/apply)
                      (mapcat #(visit ctx %) args)
                      (clojure.core/-> clojure.core/->>) (visit ctx (first args))
                      nil)))))]
      (let [scope (reduce declare-local ctx (env/parameter-bindings params))
            declared (into {} (keep (fn [param]
                                      (when-let [ty (:declared-parameter-type param)]
                                        (when (and (plain-proof-symbol param) (not (t/assumption ty))
                                                   (or (:int-range ty) (#{:ref :lit :union :coll} (:t ty))))
                                          [(:val param) ty]))))
                           (:fixed (env/split-params params)))
            scope (if (and (seq declared) (not-any? #(source-contains? (fn [n] (= 'recur (:val n))) %) body))
                    (assoc scope ::forwarded-arguments declared)
                    scope)]
        (mapcat #(visit scope %) body)))))

(defn- private-argument-sites [ctx form lexical-targets]
  (let [operator (:val (first (:children form)))]
    (when (symbol? operator)
      (case (name operator)
        "extend" (private-extension-sites ctx form)
        ("defn" "defn-") (when (#{'clojure.core/defn 'clojure.core/defn-} (proofs/stable-proof-head ctx form))
                          (let [arities (:arities (env/defn-parts form))]
                            (concat (keep #(nil-guarded-argument-site ctx %) arities)
                                    (when (seq lexical-targets)
                                      (mapcat (fn [{:keys [params body]}]
                                                (private-lexical-argument-sites ctx params body lexical-targets))
                                              arities)))))
        nil))))

(defn- extension-reference [file names node]
  (let [value (:val node)]
    (when (and (= :sym (:op node)) (symbol? value) (contains? names (name value)))
      (qualified-var file value))))

(defn- quoted-extension-name [node]
  (let [data (parse/node->data node)]
    (when (and (seq? data) (= 'quote (first data)) (symbol? (second data)))
      (second data))))

(defn- resolved-extension-reference [ctx names node]
  (let [children (:children node)
        head (first children)]
    (when (and (= 3 (count children)) (= :sym (:op head))
               (= "ns-resolve" (name (:val head)))
               (= 'clojure.core/ns-resolve (proofs/guard-symbol ctx head)))
      (let [ns-sym (quoted-extension-name (nth children 1))
            target (quoted-extension-name (nth children 2))]
        (when (and ns-sym target (contains? names (name target)))
          (symbol (str ns-sym) (name target)))))))

(defn- collect-private-argument-uses [uses ctx names sites]
  (let [file (:file ctx)
        pending (ArrayDeque.)]
    (.addAll pending (:forms file))
    (loop [uses uses]
      (if-let [node (.pollLast pending)]
        (let [target (case (:op node)
                       :sym (extension-reference file names node)
                       :list (resolved-extension-reference ctx names node)
                       nil)
              children (:children node)]
          (when (seq children)
            (.addAll pending children))
          (recur (if (contains? sites target)
                   (update uses target (fnil conj #{}) [(:file file) (:pos node)])
                   uses)))
        uses))))

(defn- private-reduction-input? [{:keys [pfile parts]}]
  (let [[{:keys [params body]} & others] (:arities parts)
        [parameter & more] (:children params)]
    (when (and (empty? others) (empty? more) (plain-proof-symbol parameter))
      (let [tail (peek body)]
        (when (some (fn [candidate]
                      (let [[operator _ source & extra] (:children candidate)]
                        (and (= :list (:op candidate)) (empty? extra)
                             (= 'reduce (t/core-name pfile (:val operator)))
                             (= (:val parameter) (plain-proof-symbol source)))))
                    [tail (second (:children tail))])
          (not-any? #(= 'recur (:val %)) (mapcat #(tree-seq :children :children %) body)))))))

(defn- private-lexical-inputs [{:keys [pfile parts]}]
  ;; This pass selects candidates only. A parameter is narrowed below
  ;; only if every use of the private Var proves its input.
  (let [[{:keys [params body]} & others] (:arities parts)
        {:keys [fixed rest]} (env/split-params params)]
    (when (and (empty? others) (seq fixed))
      (let [positions (into {} (keep-indexed (fn [i p] (when-let [sym (plain-proof-symbol p)] [sym i])) fixed))
            widths (volatile! #{})
            partition-sources (volatile! #{})
            keys-used (volatile! #{})
            named (volatile! #{})
            forwarded (volatile! #{})
            seq-test? (volatile! false)
            scan (fn [node]
                   (when (and (= :list (:op node)) (#{3 4} (count (:children node))))
                     (let [[head width] (:children node)]
                       (when-let [i (get positions (plain-proof-symbol width))]
                         (when (#{'partition-all 'partitionv-all} (t/core-name pfile (:val head)))
                           (vswap! widths conj i)
                           (when-let [source (get positions (plain-proof-symbol (last (:children node))))]
                             (vswap! partition-sources conj source))))))
                   (when (and (= :list (:op node)) (= 2 (count (:children node))))
                     (let [[head arg] (:children node)]
                       (when-let [i (get positions (plain-proof-symbol arg))]
                         (cond
                           (= :map (:op head)) (vswap! keys-used conj i)
                           (= 'namespace (t/core-name pfile (:val head))) (vswap! named conj i)
                           (and (= 1 (count fixed))
                                (#{'seq 'not-empty 'empty?} (t/core-name pfile (:val head))))
                           (vreset! seq-test? true)
                           (qualified-symbol? (:val head)) (vswap! forwarded conj i)))))
                   (= 'recur (:val node)))]
        (when-not (some #(source-contains? scan %) body)
          (cond
            (and (not rest) @seq-test?) :sequence
            (or (seq @named) (and (not rest) (or (seq @widths) (seq @keys-used) (seq @forwarded))))
            {:widths @widths :partition-sources @partition-sources
             :dispatch @keys-used :named @named :keywords (into @keys-used @forwarded)}))))))

(defn- private-argument-inputs [files env]
  (let [context #(hash-map :file (env/with-source-class-imports % (:source-class-imports env))
                           :env env :locals {})
        lexical-targets (reduce-kv (fn [targets sym entry]
                                   (if (and (:private? entry) (= :hints (:source entry)))
                                     (let [purpose (if (private-reduction-input? entry) :reduction
                                                       (private-lexical-inputs entry))]
                                       (if (or purpose
                                               (some #(some (fn [type] (or (array-component type)
                                                                        (= "java.util.regex.Matcher" (:name type))))
                                                            (:params %))
                                                     (get-in entry [:type :arities])))
                                         (assoc-in targets [(:file entry) sym] purpose)
                                         targets))
                                     targets))
                                 {} (:vars env))
        ;; Realize the lazy traversal inside each worker. Keep source order
        ;; for union construction, then check references across all files.
        file-sites (parallel/ordered-mapv
                    (fn [file]
                      (cancellation/checkpoint!)
                      (let [ctx (context file)
                            candidates (get lexical-targets (:file file))]
                        (into [] (mapcat #(private-argument-sites ctx % candidates)) (:forms file))))
                    files)
        sites (reduce (fn [sites [target site]] (update sites target (fnil conj []) site))
                      {} (mapcat identity file-sites))]
    (when (seq sites)
      (let [names (into #{} (map name) (keys sites))
            file-uses (parallel/ordered-mapv
                       (fn [file]
                         (cancellation/checkpoint!)
                         (collect-private-argument-uses {} (context file) names sites))
                       files)
            uses (reduce #(merge-with into %1 %2) {} file-uses)]
        (reduce-kv (fn [proved target sites]
                     (let [entry (get-in env [:vars target])
                           file (:file entry)
                           definition (get-in entry [:parts :name :pos])]
                       (if (and definition (= (get uses target)
                                              (into #{[file definition]} (map first) sites)))
                         (let [inputs (map second sites)
                               common (reduce set/intersection (map #(set (keys %)) inputs))]
                           (if (seq common)
                             (assoc-in proved [file target]
                                       (into {} (map (fn [i] [i (apply t/union (map #(get % i) inputs))])) common))
                             proved))
                         proved)))
                   {} sites)))))
