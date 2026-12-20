(in-ns 'typespec.check)

(defn- conditional-result [ctx node contexts [left right :as types]]
  (when-let [continuation (form-continuation ctx node)]
    (let [[surviving & others] (keep identity (map (fn [branch type]
                                                   (when (or (not= :never (:t type)) (t/assumption type))
                                                     branch))
                                                 contexts types))]
      (when (and surviving (empty? others))
        (vreset! continuation surviving))))
  (t/union-branches left right))

(defn- literal-group-read [ctx form]
  (let [[head receiver selector & extra] (:children form)]
    (when (and (= '.group (:val head)) (empty? extra) receiver
               (= 'clojure.core/.group (proofs/stable-proof-head ctx form))
               (not (env/tag-node receiver))
               (or (nil? selector)
                   (and (literal-node? selector)
                        (or (string? (:val selector)) (int? (:val selector))))))
      (when-let [id (get (:binding-ids ctx) (plain-local ctx receiver))]
        [id (if selector (:val selector) 0)]))))

(defn- proven-matcher-group [ctx test]
  (case (get-in test [:children 0 :val])
    .group (literal-group-read ctx test)
    (.find .matches .lookingAt)
    (let [[_ receiver & extra] (:children test)]
      (when (and receiver (empty? extra) (not (env/tag-node receiver))
                 (#{'clojure.core/.find 'clojure.core/.matches 'clojure.core/.lookingAt}
                  (proofs/stable-proof-head ctx test)))
        ;; A successful match guarantees group zero, even for an unknown pattern.
        (when-let [id (get (:binding-ids ctx) (plain-local ctx receiver))]
          [id 0])))
    nil))

(defn- guarded-group-context [ctx test expression]
  ;; Matcher is mutable. Identify one immediate read by its syntax node.
  ;; Never attach the fact to the matcher or carry it past another call.
  (if-let [group (and ctx (not (:guards-disabled? ctx)) (not (:enclosing-source-class ctx))
                      (proven-matcher-group ctx test))]
    (loop [form expression]
      (case (proofs/stable-proof-head ctx form)
        clojure.core/.group
        (let [[id selector :as read] (literal-group-read ctx form)
              [match-test groups] (::fresh-match-test ctx)]
          (if (or (= group read)
                  (and (identical? match-test test) (= id (first group)) (contains? groups selector)))
            (assoc ctx ::guarded-group-read form)
            ctx))
        clojure.core/let
        (recur (get-in form [:children 1 :children 1]))
        (clojure.core/.length clojure.core/conj clojure.core/assoc clojure.core/subs clojure.core/str
         clojure.core/parse-long clojure.core/parse-double clojure.core/parse-boolean clojure.core/parse-uuid
         clojure.string/trim clojure.string/upper-case clojure.string/lower-case)
        (recur (first (drop-while literal-node? (args-of form))))
        ctx))
    ctx))

(defn- nullable-parse-site [ctx expression type]
  (when (and ctx (not (:quiet ctx)) (= :list (:op expression)) (:pos expression)
             (not (:synthetic expression)) (= 2 (count (:children expression)))
             (#{:nil :union} (:t type)))
    (when-let [parser (stable-string-parser ctx (first (:children expression)))]
      (when (and (= parser (proofs/stable-proof-head ctx expression)) (t/nilable? (:env ctx) type))
        {:file (:file (:file ctx)) :pos (:pos expression)
         :message (parse-failure-reason ctx expression parser)}))))

(defn- if-form [ctx node inverted?]
  (let [expected (::callback-result ctx)
        ctx (dissoc ctx ::callback-result)
        [test then else] (args-of node)
        unstable-not? (and inverted? (not (proofs/stable-collection-callable? ctx 'clojure.core/not)))
        branches (if unstable-not?
                   (if (= t/never (infer (non-tail ctx) test)) [nil nil] [ctx ctx])
                   (condition-contexts ctx test))
        [tc fc] (if inverted? (reverse branches) branches)
        then-ctx (if inverted? tc (guarded-group-context tc test then))
        else-ctx (if (and inverted? (not unstable-not?)) (guarded-group-context fc test else) fc)
        left (if tc (infer-with-expected then-ctx then expected) t/never)
        right (if fc (if else (infer-with-expected else-ctx else expected) t/nil-t) t/never)
        result (conditional-result ctx node [tc fc] [left right])
        site (or (nullable-parse-site then-ctx then left) (nullable-parse-site else-ctx else right))]
    (if site (vary-meta result assoc ::parse-branch [(:pos node) site]) result)))

(defn- when-form [ctx node inverted?]
  (let [expected (::callback-result ctx)
        ctx (dissoc ctx ::callback-result)
        [test & body] (args-of node)
        branches (condition-contexts ctx test)
        [tc fc] (if inverted? (reverse branches) branches)
        body-ctx (if inverted? tc (guarded-group-context tc test (first body)))
        success (if tc (infer-body body-ctx body expected) t/never)
        [tracked present] (::saved-when ctx)]
    (when (and tc fc (identical? tracked node) (not= t/never success) (not (t/assumption success))
               (let [env (assoc (:env ctx) :strict-nil true)]
                 (every? #(and (not (t/may-be-nil-leaf? %)) (t/sub? env % t/some-t))
                         (t/members env success))))
      (vreset! present true))
    (conditional-result ctx node [tc fc] [success (if fc t/nil-t t/never)])))

(defn- binding-test-contexts [ctx init some?]
  (let [branches (or (emptiness-contexts ctx init some?)
                     (if some? (some-contexts ctx init) (truth-contexts ctx init))
                     [ctx ctx])]
    (if (and (not some?) (::guarded-inputs ctx) (not (env/tag-node init)))
      (require-saved-input branches ctx (plain-local ctx init))
      branches)))

(defn- bind-conditional-pattern [ctx pattern init ty]
  (let [ty (dissoc ty :fresh)
        local (when (= :sym (:op pattern)) (:val pattern))
        untagged-local? (and local (not (env/tag-node pattern)))
        captured (when (and untagged-local? (= 'find (proofs/builtin-head ctx init)))
                   (condition-capture ctx init))
        compiler-class (when untagged-local?
                         (or (compiler-value-class ctx init)
                             (compiler-instance-method-class ctx init)))
        head (when (= :list (:op init)) (first (:children init)))
        compiler-hint? (and untagged-local?
                            (or compiler-class
                                (and (plain-local ctx init) (contains? (:hinted ctx) (:val init)))
                                (and (= :sym (:op head))
                                     (compiler-hinted-var-return? ctx head))))
        projection (when-let [{:keys [type path] :as source} (stable-path ctx init)]
                     ;; A binding can be narrowed even when its source path could not be split.
                     (when (= ty (dissoc (projected-type ctx type path) :fresh))
                       source))]
    (cond-> (bind-pattern (dissoc ctx ::binding-stop) pattern ty nil projection)
      captured (assoc-in [:conditions local] captured)
      compiler-class (assoc-in [:compiler-local-classes local] compiler-class)
      compiler-hint? (update :hinted conj local))))

(defn- if-let-form [ctx node some?]
  (let [expected (::callback-result ctx)
        ctx (dissoc ctx ::callback-result)
        [bindings then else] (args-of node)
        [p init] (:children bindings)
        ty (t/allow-platform-nil (infer (non-tail ctx) init))
        positive (if some? (t/non-nil-leaf (t/remove-nil (:env ctx) ty)) (truth-part (:env ctx) ty true))
        negative (if some? (nil-part (:env ctx) ty) (truth-part (:env ctx) ty false))
        [tc fc] (binding-test-contexts ctx init some?)]
    (conditional-result ctx node [tc fc]
                        [(if (or (nil? tc) (= :never (:t positive))) t/never
                             (infer-bound-body (bind-conditional-pattern tc p init positive) [then] expected))
                         (if (or (nil? fc) (= :never (:t negative))) t/never
                             (if else (infer-with-expected fc else expected) t/nil-t))])))

(defn- when-bound [ctx node p init body some?]
  (let [expected (::callback-result ctx)
        ctx (dissoc ctx ::callback-result)
        ty (t/allow-platform-nil (infer (non-tail ctx) init))
        positive (if some? (t/non-nil-leaf (t/remove-nil (:env ctx) ty)) (truth-part (:env ctx) ty true))
        negative (if some? (nil-part (:env ctx) ty) (truth-part (:env ctx) ty false))
        [tc fc] (binding-test-contexts ctx init some?)]
    (conditional-result ctx node [tc fc]
                        [(if (or (nil? tc) (= :never (:t positive))) t/never
                             (infer-bound-body (bind-conditional-pattern tc p init positive) body expected))
                         (if (or (nil? fc) (= :never (:t negative))) t/never t/nil-t)])))

(defn- when-let-form [ctx node some?]
  (let [[bindings & body] (args-of node)
        [p init] (:children bindings)]
    (when-bound ctx node p init body some?)))

(defmethod special 'when-first [ctx node _]
  (let [[bindings & body] (args-of node)
        [pattern source & extra] (:children bindings)]
    (if (and (= :vector (:op bindings)) source (empty? extra))
      (let [temporary {:op :sym :val (gensym "when_first__") :synthetic true
                       :pos (:pos source) :display (parse/unparse source)}
            prefix {:op :list :pos (:pos source) :synthetic true}
            sequence (assoc prefix :children [{:op :sym :val 'clojure.core/seq} source])
            element (assoc prefix :children [{:op :sym :val 'clojure.core/first} temporary]
                                  :display (str "(first " (parse/unparse source) ")"))
            bound-body (assoc prefix :children (into [{:op :sym :val 'clojure.core/let}
                                                     {:op :vector :children [pattern element]}]
                                                    body))]
        (when-bound ctx node temporary sequence [bound-body] false))
      (do (report! ctx node "TSP2554" "when-first expects a two-form binding vector")
          t/unknown))))

(defn- cond-form [ctx node]
  (let [expected (::callback-result ctx)]
    (loop [ctx (dissoc ctx ::callback-result) pairs (partition 2 (args-of node)) out []]
      (cond
        (nil? ctx) (apply t/union out)
        (empty? pairs) (apply t/union (conj out t/nil-t))
        :else (let [[test branch] (first pairs)
                    [tc fc] (condition-contexts ctx test)]
                (recur fc (rest pairs)
                       (cond-> out tc (conj (infer-with-expected (guarded-group-context tc test branch)
                                                                branch expected)))))))))

(defn- logical-form [ctx args and? expected]
  (if (empty? args)
    (t/lit and?)
    (let [[a & more] args
          ty (infer-with-expected (if more (non-tail ctx) ctx) a
                                  (when (or (not and?) (empty? more)) expected))]
      (if (empty? more)
        ty
        (let [branches (tested-branch-contexts ctx a)
              [proceed stop] (if and? branches (reverse branches))
              ety (t/allow-platform-nil ty)
              proceed-type (truth-part (:env ctx) ety and?)
              stop-type (truth-part (:env ctx) ety (not and?))]
          (t/union (if stop stop-type t/never)
                   (if (and proceed (not= :never (:t proceed-type)))
                     (logical-form proceed more and? expected)
                     t/never)))))))

(defmethod special 'and [ctx node _]
  (logical-form (dissoc ctx ::callback-result) (args-of node) true (::callback-result ctx)))
(defmethod special 'or [ctx node _]
  (logical-form (dissoc ctx ::callback-result) (args-of node) false (::callback-result ctx)))

(defn- case-int? [v]
  (and (integer? v) (<= Integer/MIN_VALUE v Integer/MAX_VALUE)))

(defn- case-labels [node]
  (case (:op node)
    :list (:children node)
    :quote (cons {:op :sym :val 'quote :pos (:pos node)} (:children node))
    [node]))

(defn- case-label? [node]
  (or (literal-node? node)
      (and (= :sym (:op node)) (empty? (:directives node)) (not (env/tag-node node))
           (not (reader-parameter-token? (:val node))))))

(defn- case-tag-type? [int-mode? {:keys [t val]}]
  (or (= :nil t)
      (and (= :lit t)
           (or (ident? val) (string? val) (boolean? val)
               ;; In hash mode nonnegative int-sized keys have the same
               ;; hashCode across integer boxes. Long -1 and Integer -1 do not.
               (and (case-int? val) (or int-mode? (not (neg? val))))))))

(defn- case-count-contexts [ctx test sizes]
  (short-circuit-contexts ctx sizes
                          (fn [active size]
                            (or (count-equality-contexts active test size) [active active]))
                          false))

(defn- case-dispatch-details [ctx test operator]
  (when-not (:synthetic test)
    (let [direct (plain-local ctx test)
          subject (when-not direct
                    (or (stable-path ctx test) (keyword-dispatch-subject ctx test)))
          path (:path subject)
          local (or direct (when (and (seq path) (every? keyword? path)) (:local subject)))]
      (if local
        (local-value-details ctx local (if (seq path)
                                         (str operator " reads " (pr-str path) " from this binding")
                                         (str operator " input bound here")))
        (when-let [site (source-call-site ctx test)]
          {:related [site]})))))

(defn- report-missing-cases! [ctx node operator test missing]
  (let [literals (mapv pr-str missing)
        reasons (cond-> #{}
                  (some nil? missing) (conj :unhandled-nil)
                  (some some? missing) (conj :unhandled-value))]
    (report! ctx node "TSP8001"
             (str operator " is not exhaustive: " (str/join ", " literals)
                  (if (next literals) " are" " is") " not handled")
             (assoc (case-dispatch-details ctx test operator)
                    :missing-cases literals :reasons reasons))))

(defn- report-impossible-case-labels! [ctx test type labels members]
  (doseq [label labels :when (not (some #(= (:val label) (:val %)) members))]
    (report! ctx label "TSP2678" (str (pr-str (:val label)) " is not a possible value of " (show-ref ctx type)
                                    (suggestions/hint-suffix (:val label) (map :val members)))
             (case-dispatch-details ctx test "case"))))

(defn- check-case-labels! [ctx node test type labels members closed?]
  (if (and *case-observations* (:pos node))
    (when-not (:quiet ctx)
      ;; A label is impossible only if none of the callback invocations can reach it.
      (vswap! *case-observations* update [(:file (:file ctx)) (:pos node)]
              (fn [previous]
                (cond
                  (or (not closed?) (= ::open previous)) ::open
                  previous (-> previous (update :type t/union type) (update :members into members))
                  :else {:ctx ctx :test test :type type :labels labels :members (vec members)}))))
    (when closed? (report-impossible-case-labels! ctx test type labels members))))

(defn- report-case-observations! [cases]
  (doseq [{:keys [ctx test type labels members]} (filter map? (vals @cases))]
    (report-impossible-case-labels! ctx test type labels (distinct members)))
  (vreset! cases {}))

(defn- captured-case-type [ctx node result]
  (case (:t result)
    (:unknown :never :any) nil
    :lit result
    (inferred-return-type ctx node result)))

(defn- case-form [ctx node]
  (let [expected (::callback-result ctx)
        ctx (dissoc ctx ::callback-result)
        [test & clauses] (args-of node)
        env (:env ctx)
        tty (infer ctx test)
        ctx (java-success-context ctx test)
        default? (odd? (count clauses))
        pairs (partition 2 clauses)
        labels (mapcat (comp case-labels first) pairs)
        literal-labels? (every? case-label? labels)
        capture (::tail-case ctx)
        results (when (and capture (identical? node (:form capture)) (<= 1 (count labels) 32)
                           (every? #(#{:kw :str :bool :nil} (:op %)) labels)
                           (apply distinct? (map :val labels)))
                  (:results capture))
        subject (or (stable-path ctx test) (keyword-dispatch-subject ctx test))
        int-mode? (every? #(case-int? (:val %)) labels)
        count-test? (and literal-labels? int-mode? (some? (count-source ctx test)))
        paths (when (and subject literal-labels?)
                (for [[member rebuild] (or (:alternatives subject)
                                           (path-alternatives ctx (:type subject) (:path subject)))
                      leaf (expand-boolean member)]
                  [leaf rebuild]))
        leaves (if subject (map first paths) (mapcat expand-boolean (t/members env (eff ctx tty))))
        closed? (and literal-labels? (seq leaves) (every? #(case-tag-type? int-mode? %) leaves))
        ;; A Malli default still accepts other tags. It cannot compete
        ;; with an explicit branch, and it never closes the domain.
        fallback? (and (not closed?) (seq paths) (every? #(#{:str :kw} (:op %)) labels)
                       (every? #(or (::t/excluded-tags %) (case-tag-type? false %)) leaves))
        variants (when closed? paths)
        members (distinct leaves)
        handled (set (map :val labels))
        missing (remove #(contains? handled (:val %)) members)
        local (plain-local ctx test)
        infer-variant (fn [base labels branch default-branch?]
                        (if-let [branch-ctx (cond
                                             (nil? base) nil
                                             fallback?
                                             (refine-alternatives
                                              base subject paths
                                              (fn [leaf]
                                                (cond
                                                  (not (::t/excluded-tags leaf))
                                                  (when (contains? labels (:val leaf)) leaf)
                                                  default-branch? leaf
                                                  :else (when-let [matches (seq (filter #(t/sub? env % leaf)
                                                                                       (map t/lit (sort-by pr-str labels))))]
                                                          (apply t/union matches)))))
                                             (not closed?) base
                                             variants (refine-alternatives base subject variants
                                                                           #(when (contains? labels (:val %)) %))
                                             (some #(contains? labels (:val %)) members) base)]
                          (infer-with-expected branch-ctx branch expected)
                          t/never))]
    (when (and (not (:quiet ctx)) (not (:synthetic node)) (next labels))
      (doseq [[label original] (parse/duplicate-constants labels)]
        (report! ctx label "TSP8003" (str "duplicate case constant " (parse/unparse label))
                 :related [{:file (get-in ctx [:file :file]) :pos (:pos original)
                            :message "first occurrence of this case constant"}])))
    (check-case-labels! ctx node test tty labels members closed?)
    (when (and closed? (not default?) (seq missing))
      (report-missing-cases! ctx node "case" test (map :val missing)))
    (apply t/union
           (concat
            (for [[c branch] pairs
                  :let [branch-labels (case-labels c)
                        values (map :val branch-labels)
                        branch-ctx (cond
                                     count-test? (first (case-count-contexts ctx test values))
                                     (and local (not closed?) (every? case-label? branch-labels))
                                     (assoc-in ctx [:locals local] (apply t/union (map literal-type values)))
                                     :else ctx)]]
              (let [result (infer-variant branch-ctx (set values) branch false)]
                ;; A matched but opaque branch must never select the default.
                (when results
                  (let [type (captured-case-type ctx node result)]
                    (doseq [value values] (vswap! results assoc value type))))
                result))
            (when default?
              (let [result (infer-variant (if count-test? (second (case-count-contexts ctx test (map :val labels))) ctx)
                                          (set (map :val missing)) (last clauses) true)]
                (when results (vreset! (:default capture) (captured-case-type ctx node result)))
                [result]))))))

(defn- conditional-argument-error [head args]
  (let [binding (first args)]
    (cond
      (and (#{'if 'if-not 'if-let 'if-some} head) (not (<= 2 (count args) 3)))
      (str head " expects two or three arguments")

      (and (#{'when 'when-not 'case} head) (empty? args))
      (str head " requires a test expression")

      (and (= 'cond head) (odd? (count args)))
      "cond requires a result for each test"

      (and (#{'if-let 'if-some 'when-let 'when-some} head)
           (not (and (= :vector (:op binding)) (= 2 (count (:children binding))))))
      (str head " expects a two-form binding vector"))))

(doseq [head '[if if-not when when-not if-let if-some when-let when-some cond case]]
  (defmethod special head [ctx node _]
    (if-let [message (conditional-argument-error head (args-of node))]
      (do (report! ctx node "TSP2554" message) t/unknown)
      (case head
        (if if-not) (if-form ctx node (= head 'if-not))
        (when when-not) (when-form ctx node (= head 'when-not))
        (if-let if-some) (if-let-form ctx node (= head 'if-some))
        (when-let when-some) (when-let-form ctx node (= head 'when-some))
        cond (cond-form ctx node)
        case (case-form ctx node)))))

(defn- condp-domain [ctx expr expr-type pairs]
  ;; condp evaluates its input once. A call has no local to refine, but
  ;; its result still has a domain we can compare with literal tests.
  (when (every? (comp equality-literal-type first) pairs)
    (let [members (if-let [{:keys [type path]} (stable-path ctx expr)]
                    (map first (path-alternatives ctx type path))
                    (t/members (:env ctx) (eff ctx expr-type)))
          leaves (mapcat expand-boolean members)]
      (when (every? finite-value? leaves)
        (seq (distinct (map :val leaves)))))))

(defn- match-scalar-literal? [pattern]
  (contains? #{:kw :str :bool :nil :num :char} (:op pattern)))

(defn- match-literal? [pattern]
  (or (match-scalar-literal? pattern)
      (and (= :set (:op pattern)) (every? match-scalar-literal? (:children pattern)))))

(defn- match-literal-value [pattern]
  (if (= :set (:op pattern))
    (into #{} (map :val) (:children pattern))
    (:val pattern)))

(defn- group-match-patterns [nodes]
  (loop [[pattern & rest] nodes, patterns []]
    (if pattern
      (let [[operator predicate & remaining] rest]
        (if (= :guard (:val operator))
          (recur remaining (conj patterns {:op :list :children [pattern operator predicate]}))
          (recur rest (conj patterns pattern))))
      patterns)))

(defn- match-guard-operator [ctx predicate]
  (if-let [values (literal-set-members predicate)]
    ;; A set returns the element itself. A hit on false or nil still fails the guard.
    (into #{} (filter identity) values)
    (when-not (:guards-disabled? ctx)
      (let [head (proofs/builtin-head ctx {:op :list :children [predicate]})]
        (if (and (or (primitive-predicates head) (#{'nil? 'some?} head))
                 (= head (t/core-name (:file ctx) (:val predicate))))
          head
          (let [summary (guards/summary (:env ctx) (proofs/guard-symbol ctx predicate))]
            (when (and (= :checked (:mode summary)) (not (:projections summary))) summary)))))))

(defn- match-pattern [ctx pattern]
  (let [value (:val pattern)]
    (cond
      (= '_ value) '_
      (match-literal? pattern) #{(match-literal-value pattern)}
      (and (= :sym (:op pattern)) (simple-symbol? value) (not= '& value))
      (if (contains? (:locals ctx) value) {:local value} value)
      (= :vector (:op pattern))
      (let [elements (mapv #(match-pattern ctx %) (group-match-patterns (:children pattern)))]
        (when (every? some? elements) elements))
      (= :map (:op pattern))
      (let [entries (mapv (fn [[key value]]
                            [(when (#{:kw :str} (:op key)) (:val key))
                             (match-pattern ctx value)])
                          (partition 2 (:children pattern)))]
        (when (every? #(every? some? %) entries) {:fields entries}))
      (= :list (:op pattern))
      (let [[head marker predicate & extra :as children] (:children pattern)
            alternatives (rest children)]
        (cond
          (and (= :or (:val head)) (seq alternatives) (every? match-literal? alternatives))
          (into #{} (map match-literal-value) alternatives)

          (and (= :guard (:val marker)) (empty? extra))
          (when-let [guard (match-guard-operator ctx predicate)]
            (when-let [inner (match-pattern ctx head)]
              {:guard guard :pattern inner})))))))

(defn- match-pattern-children [pattern]
  (cond (vector? pattern) (seq pattern)
        (:guard pattern) [(:pattern pattern)]
        (:fields pattern) (map second (:fields pattern))))

(defn- match-row [ctx vector-input? width pattern]
  (let [grouped (when (= :vector (:op pattern)) (group-match-patterns (:children pattern)))
        patterns (cond
                   (= :else (:val pattern)) (vec (repeat width '_))
                   (not vector-input?) [(match-pattern ctx pattern)]
                   (= width (count grouped)) (mapv #(match-pattern ctx %) grouped))
        bindings (filter #(and (simple-symbol? %) (not= '_ %))
                         (tree-seq match-pattern-children match-pattern-children patterns))]
    (when (and patterns (every? some? patterns) (= (count bindings) (count (distinct bindings))))
      patterns)))

(declare ^:private match-columns)

(defn- match-vector-member [ctx member patterns]
  (let [width (count patterns)
        known-vector? (vector-member? member)
        [minimum maximum] (when known-vector? (length/bounds member))]
    (when (if known-vector?
            (and (<= minimum width) (or (nil? maximum) (<= width maximum)))
            (not (or (finite-value? member) (#{:map :map-of} (:t member))
                     (#{:seq :list :set} (:kind member)))))
      (let [elements (or (when known-vector? (:items member))
                         (repeat width (or (when known-vector? (:of member)) t/unknown)))]
        (when-let [matched (match-columns ctx elements patterns)]
          (update matched :certain? #(and % known-vector? (= width minimum maximum))))))))

(defn- match-alternatives [ctx actual match-member]
  (let [members (t/members (:env ctx) (eff ctx actual))
        matches (keep match-member members)]
    (when (seq matches)
      {:certain? (and (= (count members) (count matches)) (every? :certain? matches))
       :bindings (apply merge-with t/union (map :bindings matches))})))

(declare ^:private match-column)

(def ^:private match-missing-key (t/lit :clojure.core.match/not-found))

(defn- match-map-field [ctx member known-lookup? [key pattern]]
  (let [env (:env ctx)
        {:keys [status type]} (when known-lookup? (lookup-key ctx member key true))
        present-type (or type t/unknown)]
    (if (symbol? pattern)
      ;; Bare bindings and _ test for key presence. Other patterns receive
      ;; the lookup's raw result, including core.match's missing-key value.
      (when-not (= :absent status)
        (let [members (remove #(and (= :lit (:t %)) (= (:val match-missing-key) (:val %)))
                              (t/members env present-type))]
          (when (seq members)
            (when-let [matched (match-column ctx (apply t/union members) pattern)]
              (update matched :certain?
                      #(and % (= :req status)
                            (= :mismatch (:status (t/sub-result env match-missing-key present-type)))))))))
      (match-column ctx (case status
                          :req present-type
                          :absent match-missing-key
                          (t/union present-type match-missing-key))
                    pattern))))

(defn- match-map-member [ctx member fields]
  (when-not (or (finite-value? member) (#{:seq :list :set} (:kind member))
                (and (= :prim (:t member)) (scalar-primitives (:name member))))
    (let [known-lookup? (or (vector-member? member) (#{:map :map-of} (:t member))
                            (= (t/prim :map) (t/strip member)))
          matches (mapv #(match-map-field ctx member known-lookup? %) fields)]
      (when (every? some? matches)
        {:certain? (and known-lookup? (every? :certain? matches))
         :bindings (into {} (mapcat :bindings) matches)}))))

(defn- match-set-guard-parts [ctx values member]
  (reduce (fn [[yes no] value]
            (if no
              (let [[hit miss] (equality-parts ctx value no)]
                [(t/union yes hit) miss])
              (reduced [yes nil])))
          [t/never member] values))

(defn- match-guard [ctx actual {:keys [guard pattern]}]
  (let [env (:env ctx)
        members (t/members env (eff ctx actual))
        parts (cond
                (set? guard) (map #(match-set-guard-parts ctx guard %) members)
                (map? guard) [(guards/apply-summary env guard (eff ctx actual))]
                (#{'nil? 'some?} guard)
                (let [parts [(nil-part env actual) (t/remove-nil env actual)]]
                  [(if (= 'nil? guard) parts (rseq parts))])
                :else
                (let [target (t/prim (first (primitive-predicates guard)))]
                  (map #(predicate-parts ctx guard target %) members)))
        positive (apply t/union (keep first parts))]
    (when-not (= t/never positive)
      (when-let [matched (match-column ctx positive pattern)]
        (update matched :certain? #(and % (not-any? (fn [[_ no]] (and no (not= t/never no))) parts)))))))

(defn- comparable-literal? [{:keys [val] :as type}]
  (and (finite-value? type) (not (and (number? val) (Double/isNaN (double val))))))

(defn- match-literal-type [env type]
  (cond
    (comparable-literal? type) type
    (= :set (:kind type))
    (let [[minimum maximum] (length/bounds type)]
      (if (= 0 minimum maximum)
        (t/lit #{})
        (let [elements (t/members env (:of type))
              values (into #{} (map :val) elements)]
          (when (and (= minimum maximum (count values)) (every? comparable-literal? elements))
            (t/lit values)))))))

(defn- match-literals [ctx actual values]
  (let [env (:env ctx)
        members (map #(match-literal-type env %)
                     (mapcat expand-boolean (t/members env (eff ctx actual))))
        matches (fn [type] (and type (contains? values (:val type))))]
    (when (some #(or (nil? %) (matches %)) members)
      {:certain? (every? matches members)})))

(defn- match-local [ctx actual local]
  (let [env (:env ctx)
        type (get-in ctx [:locals local])
        members (map #(match-literal-type env %)
                     (mapcat expand-boolean (t/members env (eff ctx type))))]
    (if (and (seq members) (every? some? members))
      (let [values (into #{} (map :val) members)]
        (some-> (match-literals ctx actual values)
                (update :certain? #(and % (= 1 (count values))))))
      {:certain? false})))

(defn- match-column [ctx actual pattern]
  (cond
    (= '_ pattern) {:certain? true}
    (symbol? pattern) {:certain? true :bindings {pattern actual}}
    (vector? pattern) (match-alternatives ctx actual #(match-vector-member ctx % pattern))
    (:fields pattern) (match-alternatives ctx actual #(match-map-member ctx % (:fields pattern)))
    (:guard pattern) (match-guard ctx actual pattern)
    (:local pattern) (match-local ctx actual (:local pattern))
    :else (match-literals ctx actual pattern)))

(defn- match-columns [ctx state patterns]
  (let [columns (mapv #(match-column ctx %1 %2) state patterns)]
    (when (every? some? columns)
      {:certain? (every? :certain? columns)
       :bindings (into {} (mapcat :bindings) columns)})))

(defn- report-match-skip! [ctx node]
  (report! ctx (first (:children node)) "TSP7031"
           "match uses unsupported patterns: result branches were skipped" :severity :warning))

(defn- infer-match-branches [ctx node actual rows]
  (let [domains (mapv #(mapcat expand-boolean (t/members (:env ctx) (eff ctx %))) actual)
        states (or (bounded-combinations [domains]) [actual])]
    (loop [[[patterns result] & more] rows, remaining states, results [], skipped? false]
      (if (and result (seq remaining))
        (if patterns
          (let [matched (keep (fn [state]
                                (when-let [match (match-columns ctx state patterns)]
                                  (assoc match :state state)))
                              remaining)
                certain (into #{} (comp (filter :certain?) (map :state)) matched)
                bindings (apply merge-with t/union (map :bindings matched))]
            (recur more (remove certain remaining)
                   (cond-> results (seq matched) (conj (infer (reduce-kv bind ctx bindings) result)))
                   skipped?))
          (recur more remaining results true))
        (do (when skipped? (report-match-skip! ctx node))
            (apply t/union (cond-> results skipped? (conj t/unknown))))))))

(defmethod special 'clojure.core.match/match [ctx node _]
  (let [[input & clauses] (args-of node)
        vector-input? (= :vector (:op input))
        occurrences (if vector-input? (:children input) (when input [input]))
        types (mapv #(infer ctx %) occurrences)
        pairs (partition 2 clauses)
        rows (mapv (fn [[pattern result]] [(match-row ctx vector-input? (count types) pattern) result]) pairs)]
    (cond
      (nil? input)
      (do (report! ctx node "TSP2554" "match expects at least one argument") t/unknown)

      (some #{t/never} types) t/never

      (and (seq occurrences) (or (not vector-input?) (even? (count clauses)))
           (not-any? #(= :else (:val (first %))) (butlast pairs)))
      (infer-match-branches ctx node types rows)

      :else
      (do (report-match-skip! ctx node) t/unknown))))

(defn- condp-clauses [nodes]
  (loop [[test branch result & more :as left] nodes out []]
    (cond
      (nil? branch) {:pairs out :default test}
      (and (= :>> (:val branch)) result) (recur more (conj out [test result true]))
      :else (recur (drop 2 left) (conj out [test branch false])))))

(defmethod special 'condp [ctx node _]
  (let [[pred expr & clauses] (args-of node)
        {:keys [pairs default]} (condp-clauses clauses)
        env (:env ctx)
        inline? (and (seq pairs) (inline-callback? ctx pred)
                     (empty? (:directives pred)) (not (env/tag-node pred)))
        pred-type (when-not inline? (infer ctx pred))
        expr-type (infer ctx expr)
        predicate (proofs/guard-symbol ctx pred)
        regex? (and (#{'clojure.core/re-find 'clojure.core/re-matches 'clojure.core/re-seq} predicate)
                    (proofs/stable-proof-var? env predicate)
                    (not (:guards-disabled? ctx))
                    (every? #(and (empty? (:directives %)) (not (env/tag-node %))) [node pred expr]))
        regex-type (when regex?
                     (t/with-assumption
                      (apply t/union (keep #(regex-source-member ctx %) (t/read-members env (eff ctx expr-type))))
                      (t/assumption expr-type)))
        equality? (and (= '= (proofs/builtin-head ctx {:op :list :children [pred]}))
                       (not (:guards-disabled? ctx))
                       (not (::opaque-root-redefs? ctx))
                       (proofs/stable-proof-var? env 'clojure.core/=))
        domain (when equality? (condp-domain ctx expr expr-type pairs))]
    (loop [ctx ctx expr-type expr-type [[test result invoke?] & more] pairs out []
           remaining (when domain (set domain))]
      (cond
        (nil? ctx) (apply t/union out)
        (nil? test) (if default
                      (apply t/union (conj out (infer ctx default)))
                      (do (when remaining
                            (report-missing-cases! ctx node "condp" expr (filter #(contains? remaining %) domain)))
                          (apply t/union out)))
        :else (let [test-type (infer ctx test)
                    regex-clause? (and regex? (empty? (:directives test)) (not (env/tag-node test)))
                    callable (if (and regex-clause? invoke? (not= 'clojure.core/re-seq predicate))
                               (regex-match-function-type pred-type 2 (t/resolve-t env test-type) identity false)
                               pred-type)
                    matched (if inline?
                              (apply-fn-node ctx pred [test-type expr-type])
                              (apply-type ctx callable [test-type expr-type] test "condp predicate"))
                    literal (and equality? (equality-literal-type test))
                    possible? (or (nil? remaining) (contains? remaining (:val literal)))
                    remaining (when remaining (disj remaining (:val literal)))
                    [yes no] (or (when literal
                                  (equality-contexts ctx expr (:val literal)))
                                ;; Both results require a successful matcher call.
                                (when-let [branches (when regex-clause? (regex-source-contexts ctx expr))]
                                  (let [checked (first branches)]
                                    [checked checked]))
                                [ctx ctx])
                    present (truth-part (:env ctx) matched true)
                    absent (truth-part (:env ctx) matched false)
                    yes (when (and possible? (not= :never (:t present))) yes)
                    no (when-not (or (= :never (:t absent)) (and remaining (empty? remaining))) no)]
                (recur no (if regex-clause? regex-type expr-type) more
                       (cond-> out yes
                         (conj (if invoke?
                                 (apply-fn-node yes result [present])
                                 (infer yes result))))
                       remaining))))))
