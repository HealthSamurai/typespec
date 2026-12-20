(in-ns 'typespec.check)

(defn- exclude-case-label [ctx branches test a b literal-a literal-b]
  (let [[arg value] (if literal-b [a (:val literal-b)] [b (:val literal-a)])]
    (if-let [id (and (second branches) (or (string? value) (keyword? value))
                     (not (:guards-disabled? ctx)) (not (:enclosing-source-class ctx))
                     (not (env/tag-node arg)) (proofs/stable-proof-head ctx test)
                     (proofs/stable-collection-callable? ctx 'clojure.core/=)
                     (get (:binding-ids ctx) (plain-local ctx arg)))]
      (update-in branches [1 ::excluded-case-labels id] (fnil conj #{}) value)
      branches)))

(defn- binary-equality-contexts [ctx test h a b]
  (let [literal-a (equality-literal-type a)
        literal-b (equality-literal-type b)
        value-a (:val literal-a)
        value-b (:val literal-b)
        comparison (proofs/guard-symbol ctx (first (:children test)))
        stable-comparison? (and (= comparison (symbol "clojure.core" (name h)))
                                (proofs/stable-collection-callable? ctx comparison))
        branches (or (local-nil-equality-contexts ctx a b)
                     (class-equality-contexts ctx a b)
                     (class-equality-contexts ctx b a)
                     (cond (and literal-a literal-b)
                           (if (= value-a value-b) [ctx nil] [nil ctx])
                           literal-b (or (count-equality-contexts ctx a value-b)
                                         (when stable-comparison? (namespace-equality-contexts ctx a value-b))
                                         (equality-contexts ctx a value-b)
                                         (keyword-tag-contexts ctx a value-b))
                           literal-a (or (count-equality-contexts ctx b value-a)
                                         (when stable-comparison? (namespace-equality-contexts ctx b value-a))
                                         (equality-contexts ctx b value-a)
                                         (keyword-tag-contexts ctx b value-a)))
                     (when (and stable-comparison? (not (:guards-disabled? ctx))
                                (nil? literal-a) (nil? literal-b)
                                (empty? (:directives test)) (not (env/tag-node test))
                                (empty? (:directives (first (:children test))))
                                (not (env/tag-node (first (:children test)))))
                       (or (named-keyword-contexts ctx a b)
                           (named-keyword-contexts ctx b a)
                           (matching-tag-contexts ctx a b)
                           (matching-tag-contexts ctx b a)))
                     [ctx ctx])
        branches (if (and stable-comparison? (or literal-a literal-b))
                   (exclude-case-label ctx branches test a b literal-a literal-b)
                   branches)]
    (if (= '= h)
      (if (and stable-comparison? (::loop-index-limits ctx))
        (sentinel-equality-contexts ctx a b branches)
        branches)
      (vec (reverse branches)))))

(defn- registered-spec-contexts [ctx h a b]
  (let [env (:env ctx)
        spec (:val a)
        changed (or (env/runtime-spec-mutation env spec)
                    (when (or (get-in env [:var-declarations h :root-may-change?])
                              (get-in env [:var-declarations h :root-rebound?]))
                      {:reason :redefined-validation-predicate}))
        expected (when-not changed (t/runtime-spec-type env spec))
        validation (get-in env [:validation-specs spec])
        valid-evidence? (and validation (not (:reason validation)) (stable-path ctx b)
                             (not changed) (not (:guards-disabled? ctx)))
        accepted (fn [current]
                   (if (and (not (#{:unknown :any} (:t (t/resolve-t env current))))
                            (t/sub? env current expected))
                     current
                     expected))
        possibly-valid? (fn [leaf]
                          (or (not (finite-value? leaf))
                              (not= :mismatch (:status (t/contract-sub-result env leaf expected)))))]
    (when-let [reason (:reason (or changed validation))]
      (coverage/uncovered! ctx a reason)
      (when (#{:warning :error} (get-in ctx [:opts :levels 'TSP260-02]))
        (report! ctx a "TSP260-02" (str "cannot use Spec " spec " as validation evidence (" (name reason) ")")
                 :severity :warning :reasons #{reason}
                 :related (when-let [site (:pos (or changed validation))]
                            [{:file (:file (or changed validation)) :pos site
                              :message (if changed "runtime Spec registration" "Spec declaration")}]))))
    (cond
      changed [ctx ctx]
      valid-evidence?
      (do (when coverage/*state* (coverage/trusted! ctx :spec-registry))
          (let [trusted (cond-> ctx (::test-evidence ctx)
                          (update ::test-evidence assoc :proof :trusted :dependency (str spec)))]
            (or (refine-path trusted b
                             (fn [leaf] [(when (possibly-valid? leaf) (t/validated-type spec)) leaf]))
                [ctx ctx])))
      :else (or (when-not (#{:unknown :any} (:t (t/resolve-t env expected)))
                  (refine-path ctx b (fn [leaf] [(when (possibly-valid? leaf) (accepted leaf)) leaf])))
                [ctx ctx]))))

(defn- narrow-test [ctx test h]
  (let [env (:env ctx)
        [a b :as args] (vec (rest (:children test)))
        local (plain-local ctx test)
        {captured-test :test captured-head :head} (active-condition ctx local)
        nilable-test? (or (#{'find 'some} captured-head) (regex-test-heads captured-head))
        applied (when (= 'apply h) (applied-predicate ctx test))
        range-test? (and (= 'clojure.spec.alpha/int-in-range? h) (= 3 (count args)))
        validation-plan (cond
                          range-test? (integer-range-plan ctx nil [a b])
                          (= 'clojure.spec.alpha/valid? h) (spec-predicate-plan ctx h args))]
    (cond
      (and captured-test (not nilable-test?))
      ;; Replay explains the operands of the initializer. The saved result
      ;; itself also has a known truth value on each branch.
      (let [[tc fc] (narrow ctx captured-test)]
        [(when tc (local-truth-branch tc local true))
         (when fc (local-truth-branch fc local false))])

      (literal-node? test)
      (if (:val test) [ctx nil] [nil ctx])

      local
      (let [branches (or (when (or nilable-test? (get-in ctx [:projections local]))
                           (truth-contexts ctx test))
                         [(local-truth-branch ctx local true) (local-truth-branch ctx local false)])]
        (cond-> branches
          (::guarded-inputs ctx) (require-saved-input ctx local)
          (::when-test-bindings ctx) (update 0 #(require-saved-when-inputs ctx local %))))

      (#{'some? 'nil?} h)
      (if-let [branches (when (and (= 1 (count args))
                                   (or (= 'nil? h) (proofs/stable-collection-callable? ctx 'clojure.core/some?)))
                          (or (some-contexts ctx a)
                              (when (and (= :list (:op a)) (not (:guards-disabled? ctx)))
                                (emptiness-contexts ctx a true))))]
        (if (= 'some? h) branches (vec (rseq branches)))
        [ctx ctx])

      (and (= 'class? h) (= 1 (count args))
           (= 'clojure.core/class? (proofs/stable-proof-head ctx test))
           (= :class (nth (guarded-input ctx a) 2 nil)))
      (guarded-input-contexts ctx a)

      (and (#{'true? 'false?} h) (= 1 (count args)) (not (:guards-disabled? ctx)))
      (or (refine-path ctx a #(mapv (fn [part] (when-not (= t/never part) part))
                                   (guards/boolean-identity-parts env (= 'true? h) %)))
          [ctx ctx])

      (and (= 'reduced? h) (= 1 (count args))
           (proofs/stable-collection-callable? ctx 'clojure.core/reduced?))
      (or (refine-path ctx a #(mapv (fn [part] (when-not (= t/never part) part))
                                   (reduced-value-parts ctx %)))
          [ctx ctx])

      (and (= 1 (count args)) (blank-guard? ctx h))
      (or (refine-path ctx a #(mapv (fn [ty] (when-not (= t/never ty) ty)) (guards/blank-parts %)))
          [ctx ctx])

      (and (#{'boolean 'not} h) (= 1 (count args)))
      (let [operator (proofs/guard-symbol ctx (first (:children test)))]
        (if (and operator (proofs/stable-collection-callable? ctx operator))
          (if (= 'not h)
            (let [[truthy falsey] (narrow ctx a)] [falsey truthy])
            (or (boolean-cast-contexts ctx a) [ctx ctx]))
          [ctx ctx]))

      ;; An unbounded search is truthy even at position zero.
      (#{'clojure.string/includes? 'clojure.string/starts-with? 'clojure.string/ends-with?
         'clojure.string/index-of 'clojure.string/last-index-of} h)
      (let [ctx (string-search-context ctx test h)]
        (or (substring-test-contexts ctx test h) [ctx ctx]))

      (#{'empty? 'seq 'not-empty 'peek 'next 'nnext} h) (or (emptiness-contexts ctx test false) [ctx ctx])
      (and (#{'zero? 'pos? 'neg? 'integer? 'int? 'nat-int? 'neg-int? 'pos-int?
              'number? 'ratio? 'rational? 'decimal? 'float? 'double? 'NaN? 'infinite? 'map-entry? 'ifn? 'fn?
              'uuid? 'uri? 'sequential?} h)
           (or (:guards-disabled? ctx)
               (not (proofs/stable-collection-callable? ctx (symbol "clojure.core" (name h))))))
      [ctx ctx]

      (and (#{'zero? 'pos? 'neg?} h) (= 1 (count args))
           (not (:guards-disabled? ctx))
           (proofs/stable-proof-var? env (proofs/guard-symbol ctx (first (:children test)))))
      (if-let [branches (when (#{'zero? 'pos?} h) (count-equality-contexts ctx a 0))]
        (if (= 'zero? h) branches (vec (rseq branches)))
        ;; zero?, pos? and neg? throw on nil before choosing a branch.
        (let [split #(if (= :nil (:t %))
                       [nil nil]
                       (mapv (fn [part] (when-not (= t/never part) part))
                             (guards/numeric-sign-parts h %)))]
          (or (when (and (literal-node? a) (number? (:val a)))
                (mapv #(when % ctx) (split (t/lit (:val a)))))
              (refine-path ctx a split)
              [ctx ctx])))
      (= 'and h) (logical-contexts ctx args true)
      (= 'or h) (logical-contexts ctx args false)

      applied (applied-predicate-contexts ctx applied)

      (and (#{'= 'not=} h) (> (count args) 2)
           (not (:guards-disabled? ctx))
           (= (symbol "clojure.core" (name h)) (proofs/stable-proof-head ctx test))
           (proofs/stable-collection-callable? ctx 'clojure.core/=))
      (let [branches (or (chained-count-contexts ctx args) [ctx ctx])]
        (if (= '= h) branches (vec (rseq branches))))

      (and (#{'= 'not=} h) (= 2 (count args)))
      (binary-equality-contexts ctx test h a b)

      (and (#{'< '<= '> '>=} h) (= 2 (count args))
           (proofs/stable-proof-var? env (proofs/guard-symbol ctx (first (:children test)))))
      (let [contexts (or (count-order-contexts ctx h a b) (fixed-order-contexts ctx h a b))
            contexts (or (when-let [counts (::repeated-vector-counts ctx)]
                           (repeated-vector-count-contexts ctx counts h a b contexts))
                         contexts [ctx ctx])]
        (if (and (::rectangular-sizes ctx)
                 (proofs/stable-collection-callable? ctx (proofs/guard-symbol ctx (first (:children test)))))
          (padded-size-order-contexts ctx h a b contexts)
          contexts))

      (and (= 'contains? h) (= 2 (count args)))
      (let [[hit miss :as branches] (or (presence-contexts ctx a b)
                                        (dictionary-key-contexts ctx a b 'clojure.core/contains?)
                                        (membership-contexts ctx a b)
                                        [ctx ctx])]
        ;; A hit rules out a nil receiver even with an unknown key.
        ;; A miss still permits nil, and the stored value may be nil.
        (if (and hit (not (:guards-disabled? ctx)) (plain-local hit a)
                 (= 'clojure.core/contains? (proofs/stable-proof-head ctx test))
                 (proofs/stable-collection-callable? ctx 'clojure.core/contains?))
          [(first (or (some-contexts hit a) [hit])) miss]
          branches))

      (and (#{'every? 'not-every?} h) (= 2 (count args)))
      (let [operator (proofs/guard-symbol ctx (first (:children test)))]
        (or (when (and (= operator (symbol "clojure.core" (name h)))
                       (proofs/stable-collection-callable? ctx operator))
              (or (every-collection-contexts ctx h a b)
                  (when-not (:guards-disabled? ctx) (every-lookup-contexts ctx h a b))))
            [ctx ctx]))

      (and (= 'instance? h) (= 2 (count args)))
      (or (class-instance-contexts ctx a b) [ctx ctx])

      (and (= 'satisfies? h) (= 2 (count args)))
      (or (when-let [protocol (stable-protocol-name ctx a)]
            (when-let [[_ negative]
                       (refine-path (assoc ctx :env (assoc env :strict-nil true)) b
                                    (fn [member]
                                      [member (when-not (directly-implements-protocol? env protocol member) member)]))]
              [ctx (some-> negative (assoc :env env))]))
          [ctx ctx])

      (and (= 'record? h) (= 1 (count args)))
      (let [strict (assoc ctx :env (assoc env :strict-nil true))]
        (if-let [branches (refine-path strict a #(instance-parts strict "clojure.lang.IRecord" %))]
          (mapv #(some-> % (assoc :env env)) branches)
          [ctx ctx]))

      (and (builtins/jvm-type-predicates h) (= 1 (count args)))
      (or (refine-path ctx a #(instance-parts ctx (builtins/jvm-type-predicates h) %)) [ctx ctx])

      validation-plan
      (or (refine-path ctx (if range-test? (nth args 2) b)
                       #(mapv (fn [part] (when-not (= t/never part) part))
                              (split-spec-predicate ctx validation-plan %)))
          [ctx ctx])

      (and (= 'clojure.spec.alpha/valid? h) (= 2 (count args)) (= :kw (:op a)))
      (registered-spec-contexts ctx h a b)

      (and (= 'clojure.spec.alpha/invalid? h) (= 1 (count args)))
      (or (refine-path ctx a #(invalid-parts ctx %)) [ctx ctx])

      (and (= 'integer? h) (= 1 (count args)))
      (or (refine-path ctx a #(mapv (fn [part] (when-not (= t/never part) part))
                                    (guards/integer-parts env %))) [ctx ctx])

      (and (or (guards/exact-number-predicates h) (t/collection-interface-predicates h)
               (#{'double? 'float? 'NaN? 'infinite? 'map-entry? 'ifn? 'fn? 'seqable? 'counted?} h))
           (= 1 (count args)) (not (:guards-disabled? ctx))
           (proofs/stable-collection-callable? ctx (symbol "clojure.core" (name h))))
      (or (refine-path ctx a #(mapv (fn [type] (when-not (= t/never type) type))
                                    (guards/split env (guards/unary-type-test (symbol "clojure.core" (name h))) %)))
          [ctx ctx])

      (and (primitive-predicates h) (= 1 (count args)))
      (let [[kind predicate] (primitive-predicates h)]
        (if (and (literal-node? a) (t/fixed-integer-predicate-range h))
          (if (predicate (:val a)) [ctx nil] [nil ctx])
          (or (refine-path ctx a #(predicate-parts ctx h (t/prim kind) %)) [ctx ctx])))

      (and (= 1 (count args)) (t/qualification-target h))
      (let [target (t/qualification-target h)]
        (or (refine-path ctx a #(mapv (fn [ty] (when-not (= t/never ty) ty))
                                    (guards/qualification-parts env target %)))
            [ctx ctx]))

      :else (or (when (and (= 'identical? h) (= 2 (count args)) (not (:guards-disabled? ctx))
                           (proofs/stable-collection-callable? ctx 'clojure.core/identical?))
                  (identical-contexts ctx a b))
                (array-class-contexts ctx test h)
                (when-let [[receiver subject] (class-instance-operands ctx h args)]
                  (class-instance-contexts ctx receiver subject))
                (when-let [operand (optional-test-operand ctx h args)]
                  (optional-test-contexts ctx operand))
                (when-let [[method value] (objects-null-test ctx test)]
                  (when-let [parts (some-contexts ctx value)]
                    (if (= "isNull" method) (vec (rseq parts)) parts)))
                (literal-lookup-contexts ctx test)
                (when (= 1 (count args)) (composed-predicate-contexts ctx test a))
                (when-let [expanded (env/predicate-combination-test (partial proofs/builtin-head ctx) test)]
                  (narrow ctx expanded))
                (when-let [summary (guard-call ctx test)]
                  (guard-call-contexts ctx args summary))
                (truth-contexts ctx test) [ctx ctx]))))

(def ^:private nil-pair-states [[false false] [false true] [true false] [true true]])

(defn- nullable-local-pair [ctx test head]
  (when (#{'= 'not=} head)
    (let [[_ a b & extra] (:children test)
          nodes [a b]
          names (mapv #(when-not (env/tag-node %) (plain-local ctx %)) nodes)
          bindings (select-keys (:binding-ids ctx) names)]
      (when (and (empty? extra) (= 2 (count bindings))
                 (every? #(let [ty (eff ctx (get-in ctx [:locals %]))]
                            (and (t/nilable? (:env ctx) ty)
                                 (not= t/never (t/remove-nil (:env ctx) ty))))
                         names))
        {:nodes nodes :bindings bindings :states nil-pair-states}))))

(defn- active-nil-pair [ctx]
  (when-let [{:keys [bindings] :as pair} (::nil-pair ctx)]
    (when (= bindings (select-keys (:binding-ids ctx) (keys bindings)))
      pair)))

(defn- partition-nil-pair [ctx {:keys [nodes]} state]
  (reduce (fn [branch [node nil?]]
            (when branch
              (let [[present absent] (or (some-contexts branch node) [branch branch])]
                (if nil? absent present))))
          (assoc ctx ::partitioning-nil-pair? true)
          (map vector nodes state)))

(defn- correlated-nil-states? [states]
  (< (count states) (* (count (distinct (map first states)))
                       (count (distinct (map second states))))))

(defn- test-evidence [ctx test]
  (when (and (get-in ctx [:opts ::capture-refinements]) (:pos test))
    (let [head (when (= :list (:op test)) (proofs/guard-symbol ctx (first (:children test))))
          summary (when head (guard-call ctx test))]
      (cond-> {:file (:file (:file ctx)) :pos (:pos test)
               :predicate (str (or head 'truthiness))
               :proof (if (= :trusted (:mode summary)) :trusted :checked)}
        summary (assoc :dependency (str head))))))

(defn- narrow*
  "Truth and falsity contexts. A nil context denotes an unreachable path."
  [ctx test]
  (let [prior (::test-evidence ctx)
        site (test-evidence ctx test)
        ctx (cond-> ctx site (assoc ::test-evidence site))
        head (proofs/builtin-head ctx test)
        pair (when-not (or (::partitioning-nil-pair? ctx) (:guards-disabled? ctx))
               (or (active-nil-pair ctx) (nullable-local-pair ctx test head)))
        branches (if pair
                   (let [paths (keep (fn [state]
                                       (when-let [branch (partition-nil-pair (dissoc ctx ::test-evidence) pair state)]
                                         [state (narrow-test (cond-> branch site (assoc ::test-evidence site)) test head)]))
                                     (:states pair))
                         base (dissoc ctx ::nil-pair)]
                     (mapv (fn [outcome]
                             (let [surviving (keep (fn [[state branches]]
                                                     (when-let [branch (nth branches outcome)]
                                                       [state (dissoc branch ::partitioning-nil-pair? ::nil-pair)]))
                                                   paths)
                                   states (mapv first surviving)]
                               (when-let [joined (join-contexts base (map second surviving))]
                                 (cond-> joined
                                   (correlated-nil-states? states) (assoc ::nil-pair (assoc pair :states states))))))
                           [0 1]))
                   (narrow-test ctx test head))]
    (if (or prior (::test-evidence ctx))
      (mapv #(when % (if prior (assoc % ::test-evidence prior) (dissoc % ::test-evidence))) branches)
      branches)))

(defn- narrow [ctx test]
  (timings/measured :narrowing (narrow* ctx test)))

(declare ^:private java-success-context)

(defn- tested-branch-contexts [ctx test]
  (let [[tc fc :as branches] (narrow (java-success-context ctx test) test)]
    (if (get-in ctx [:env :strict-nil])
      (case (proofs/builtin-head ctx test)
        and [(when tc (java-success-context tc test true)) fc]
        or [tc (when fc (java-success-context fc test false))]
        branches)
      branches)))

(defn- non-tail [ctx]
  (if (get-in ctx [:recur-target :non-tail?])
    ctx
    (assoc ctx :recur-target {:non-tail? true})))

(defn- condition-contexts [ctx test]
  ;; Permissive platform reads do not prove a false branch unreachable.
  (let [ty (t/allow-platform-nil (infer (non-tail ctx) test))
        [tc fc] (tested-branch-contexts ctx test)]
    [(when-not (= :never (:t (truth-part (:env ctx) ty true))) tc)
     (when-not (= :never (:t (truth-part (:env ctx) ty false))) fc)]))
