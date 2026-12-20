(in-ns 'typespec.check)

(defn- regex-source-member [ctx leaf]
  (let [class-name "java.lang.CharSequence"
        bound (t/class-type class-name)]
    (if (= :unknown (:t leaf))
      (assoc (t/non-nil-leaf leaf) :upper-bound (or (:upper-bound leaf) bound))
      (some-> (first (instance-parts ctx class-name leaf)) t/non-nil-leaf))))

(defn- regex-source-contexts [ctx source]
  (refine-path ctx source (fn [leaf] [(regex-source-member ctx leaf) leaf])))

(defn- regex-call-contexts [ctx node]
  (when-let [source (regex-guard-source ctx node (proofs/builtin-head ctx node))]
    (let [branches (regex-source-contexts ctx source)
          pattern (second (:children node))
          local (plain-local ctx source)]
      (if-let [kind (and (first branches) local (= :regex (:op pattern))
                         (empty? (:directives pattern)) (not (env/tag-node pattern))
                         (= 'clojure.core/re-matches (proofs/stable-proof-head ctx node))
                         (proofs/stable-collection-callable? ctx 'clojure.core/re-matches)
                         (string-search-operand ctx source)
                         (some-> (:pattern pattern) regex/decimal-text))]
        (assoc-in branches [0 :locals local :decimal-text] kind)
        branches))))

(defn- regex-contexts [ctx node]
  (or (regex-call-contexts ctx node)
      (captured-nilable-contexts ctx node regex-test-heads regex-call-contexts)))

(defn- some-call-contexts [ctx node]
  (when (and (= 'some (proofs/builtin-head ctx node)) (= 3 (count (:children node)))
             (not (:guards-disabled? ctx))
             (empty? (:directives node)) (not (env/tag-node node))
             (= 'clojure.core/some (proofs/guard-symbol ctx (first (:children node))))
             (proofs/stable-collection-callable? ctx 'clojure.core/some)
             (proofs/stable-collection-callable? ctx 'clojure.core/seq))
    (if-let [pair (character-match ctx node '#{clojure.core/some})]
      (record-character-match nil ctx pair 0)
      (refine-path ctx (nth (:children node) 2)
                   (fn [member]
                     ;; A match requires an element. Failure also allows a nonempty source.
                     [(if (or (#{:nil :never} (:t member))
                              (and (= :coll (:t member)) (#{:seq :list :vector :set} (:kind member))
                                   (not (:platform member))))
                        (second (guards/count-order-parts 1 member))
                        member)
                      member])))))

(defn- some-result-contexts [ctx node]
  (or (some-call-contexts ctx node)
      (captured-nilable-contexts ctx node #{'some} some-call-contexts)))

(defn- namespace-member-result [member]
  (if-some [scope (::t/identifier-namespace member)]
    (t/lit scope)
    (when-some [qualified? (t/name-qualification member)]
      (cond
        (not qualified?) t/nil-t
        (= :lit (:t member)) (t/lit (namespace (:val member)))
        :else (t/prim :string)))))

(defn- namespace-operand [ctx node]
  (let [[head arg & more] (:children node)]
    (when (and arg (empty? more) (= 'namespace (proofs/builtin-head ctx node)) (not (:guards-disabled? ctx))
               (empty? (:directives head)) (not (env/tag-node head))
               (= 'clojure.core/namespace (proofs/guard-symbol ctx head))
               (proofs/stable-collection-callable? ctx 'clojure.core/namespace))
      arg)))

(defn- namespace-contexts [ctx node]
  (when-let [arg (namespace-operand ctx node)]
    (refine-path ctx arg #(mapv (fn [ty] (when-not (= t/never ty) ty))
                               (guards/namespace-parts (:env ctx) %)))))

(defn- namespace-equality-contexts [ctx node value]
  (when-let [subject (and (string? value) (namespace-operand ctx node))]
    (refine-path ctx subject #(mapv (fn [ty] (when-not (= t/never ty) ty))
                                   (guards/namespace-equality-parts value %)))))

(defn- vector-read-key [ctx node]
  ;; A homogeneous vector describes all elements. Keep evidence for one
  ;; index separate so that reads at other indices retain nullable elements.
  (when (and (= :list (:op node)) (not (:guards-disabled? ctx))
             (not (:enclosing-source-class ctx))
             (empty? (:directives node)) (not (env/tag-node node)))
    (let [[head a b default & extra] (:children node)
          [source index]
          (cond
            (and a (nil? b) (plain-local ctx head))
            [head (vector-invocation-index ctx head a)]

            (and a (nil? b))
            [a (positional-callback-index ctx head)]

            (and b (empty? extra) (= 'clojure.core/nth (proofs/stable-proof-head ctx node))
                 (proofs/stable-collection-callable? ctx 'clojure.core/nth)
                 (nil-lookup-default? ctx default))
            [a (stable-selector-value ctx b)]

            (and b (not (plain-local ctx head)))
            (when-let [[source selector] (single-map-read ctx node)]
              [source (stable-selector-value ctx selector)]))
          local (when (and (int? index) (<= 0 index Integer/MAX_VALUE)
                           (not (env/tag-node source)))
                  (plain-local ctx source))]
      (when-let [id (and local (get (:binding-ids ctx) local))]
        (let [type (local-type ctx local)]
          (when (and (not (t/assumption type))
                     (every? #(or (= :nil (:t %)) (= :vector (:kind %)))
                             (t/members (:env ctx) type)))
            [id index]))))))

(defn- refine-present-read [ctx node split]
  (let [[hit miss :as branches] (refine-path ctx node split)]
    (if-let [key (when (or hit (nil? branches)) (vector-read-key ctx node))]
      ;; Direct vector calls and two-argument nth can throw before the
      ;; branch is entered. Only record what a successful read proves.
      [(update (or hit ctx) ::non-nil-positions (fnil conj #{}) key)
       (if branches miss ctx)]
      branches)))

(def ^:private string-parsers
  '#{clojure.core/parse-long clojure.core/parse-double clojure.core/parse-boolean clojure.core/parse-uuid})

(defn- stable-string-parser [ctx head]
  (when (and (= :sym (:op head)) (empty? (:directives head)) (not (env/tag-node head)))
    (when-let [op (string-parsers (proofs/guard-symbol ctx head))]
      (when (proofs/stable-collection-callable? ctx op) op))))

(defn- guarded-input [ctx node]
  (when (and (= :list (:op node)) (not (:guards-disabled? ctx)) (not (:enclosing-source-class ctx))
             (empty? (:directives node)) (not (env/tag-node node)))
    (let [[head source step] (:children node)
          op (:val head)]
      (when (and (symbol? op) source (= :sym (:op source)) (not (env/tag-node source)))
        (when-let [local (plain-local ctx source)]
          (when-let [id (get-in ctx [:binding-ids local])]
            (cond
              (and (#{"some->" "some->>"} (name op))
                   (#{'clojure.core/some-> 'clojure.core/some->>} (proofs/stable-proof-head ctx node))
                   (proofs/stable-collection-callable? ctx 'clojure.core/nil?))
              ;; Later steps are skipped when the first parser returns nil.
              [local id (stable-string-parser ctx step)]

              (and (nil? step) (= "class" (name op))
                   (= 'clojure.core/class (proofs/stable-proof-head ctx node))
                   (proofs/stable-collection-callable? ctx 'clojure.core/class))
              [local id :class]

              (and (nil? step) (#{"parse-long" "parse-double" "parse-boolean" "parse-uuid"} (name op)))
              (when-let [parser (stable-string-parser ctx head)]
                [local id parser]))))))))

(defn- nil-presence-parts [leaf]
  ;; False has a runtime class. Only (class nil) is nil.
  (let [present (t/non-nil-leaf leaf)]
    [(when-not (= t/never present) present)
     (when (t/may-be-nil-leaf? leaf) t/nil-t)]))

(defn- require-guarded-input [branch [local id parser]]
  ;; A non-nil result excludes nil at the start. False passes through
  ;; some->, and any later step can still return nil.
  (if (and branch id (= id (get-in branch [:binding-ids local])) (not (:guards-disabled? branch)))
    (let [parts (refine-path branch {:op :sym :val local}
                             (if parser
                               #(predicate-parts branch 'string? (t/prim :string) %)
                               (fn [leaf]
                                 (let [ty (t/non-nil-leaf leaf)]
                                   [(when-not (= t/never ty) ty) leaf]))))
          present (if parts (first parts) branch)]
      (cond-> present
        (and present parser) (update ::successful-parses (fnil conj #{}) [id parser])))
    branch))

(defn- refine-guarded-input [[tc fc :as branches] [local id kind :as input]]
  (if (= :class kind)
    (let [split (fn [branch]
                  (when (and branch (= id (get-in branch [:binding-ids local])) (not (:guards-disabled? branch)))
                    (refine-path branch {:op :sym :val local} nil-presence-parts)))
          left (split tc)
          right (if (identical? tc fc) left (split fc))]
      [(if left (first left) tc) (if right (second right) fc)])
    (update branches 0 require-guarded-input input)))

(defn- guarded-input-contexts [ctx node]
  (when-let [input (guarded-input ctx node)]
    (refine-guarded-input [ctx ctx] input)))

(defn- require-saved-input [branches ctx local]
  (if-let [input (get (::guarded-inputs ctx) (get (:binding-ids ctx) local))]
    (refine-guarded-input branches input)
    branches))

(defn- truth-contexts [ctx node]
  (or (guarded-input-contexts ctx node)
      (find-contexts ctx node)
      (regex-contexts ctx node)
      (some-result-contexts ctx node)
      (namespace-contexts ctx node)
      (dictionary-read-contexts ctx node ::truthy-map-keys)
      (refine-present-read ctx node (fn [leaf]
                                     (for [truthy? [true false]
                                           :let [ty (truth-part (:env ctx) leaf truthy?)]]
                                       (when-not (= :never (:t ty)) ty))))))

(defn- clear-absent-bindings [ctx local]
  (when ctx
    (reduce-kv (fn [ctx sym binding-id]
                 (if (= binding-id (get (:binding-ids ctx) sym))
                   (update-in ctx [:locals sym] #(t/remove-nil (:env ctx) %))
                   ctx))
               ctx (get-in ctx [:missing-of local]))))

(defn- peek-contexts [ctx node]
  (when-let [source (vector-peek-source ctx node)]
    (when-let [[_ present] (refine-path ctx source #(guards/count-parts 0 %))]
      [present ctx])))

(declare ^:private local-truth-branch)

(defn- require-saved-when-inputs [ctx local branch]
  (if-let [inputs (when (and branch (::when-test-bindings ctx) (not (:guards-disabled? ctx)))
                    (get (::when-test-bindings ctx) (get-in ctx [:binding-ids local])))]
    (reduce-kv (fn [current input id]
                 (when current
                   (if (= id (get-in current [:binding-ids input]))
                     (local-truth-branch current input true)
                     current)))
               branch inputs)
    branch))

(defn- tail-contexts [ctx node]
  ;; next and nnext return a nonempty seq or nil. Element truthiness
  ;; plays no part, including when the first item in the tail is nil.
  (when (and (= :list (:op node)) (= 2 (count (:children node)))
             (not (:guards-disabled? ctx)) (empty? (:directives node))
             (not (env/tag-node node)))
    (let [[head source] (:children node)
          op (proofs/guard-symbol ctx head)
          cutoff (case op clojure.core/next 2 clojure.core/nnext 3 nil)]
      (when (and cutoff (proofs/stable-collection-callable? ctx op))
        (some-> (refine-path ctx source #(guards/count-order-parts cutoff %)) rseq vec)))))

(defn- some-contexts [ctx node]
  (when-let [branches
             (or (guarded-input-contexts ctx node)
                 (find-contexts ctx node)
                 (regex-contexts ctx node)
                 (some-result-contexts ctx node)
                 (namespace-contexts ctx node)
                 (refine-present-read ctx node nil-presence-parts)
                 (dictionary-read-contexts ctx node ::non-nil-map-keys)
                 (tail-contexts ctx node)
                 (peek-contexts ctx node))]
    (if-let [local (plain-local ctx node)]
      (cond-> (update branches 1 clear-absent-bindings local)
        (::guarded-inputs ctx) (require-saved-input ctx local)
        (::when-test-bindings ctx) (update 0 #(require-saved-when-inputs ctx local %)))
      branches)))

(defn- identical-contexts [ctx a b]
  (let [right (equality-literal-type b)
        [source marker] (if (or (= t/nil-t right) (keyword? (:val right)))
                          [a right] [b (equality-literal-type a)])]
    (cond
      (= t/nil-t marker) (some-> (some-contexts ctx source) rseq vec)
      (keyword? (:val marker)) (equality-contexts ctx source (:val marker)))))

(defn- sequence-size-parts [member]
  ;; A non-seqable alternative throws before either branch can execute.
  (if (guards/non-seqable-input? member)
    [nil nil]
    (guards/count-parts 0 member)))

(defn- sequence-emptiness-contexts [ctx source]
  ;; rest itself is always truthy. Testing its contents is equivalent to
  ;; checking whether the input has a second element, even when it is nil.
  (or (when (and (= :list (:op source)) (= 2 (count (:children source)))
                 (empty? (:directives source)) (not (env/tag-node source)))
        (let [[head input] (:children source)
              op (proofs/guard-symbol ctx head)
              cutoff (case op (clojure.core/rest clojure.core/next) 2 clojure.core/nnext 3 nil)]
          (when (and cutoff (not (:guards-disabled? ctx)) (proofs/stable-collection-callable? ctx op))
            (refine-path ctx input #(guards/count-order-parts cutoff %)))))
      (size-contexts ctx source sequence-size-parts 0)))

(defn- emptiness-contexts [ctx node some?]
  (let [[source & extra] (rest (:children node))]
    (when (and source (empty? extra))
      (case (proofs/builtin-head ctx node)
        seq (when (proofs/stable-collection-callable? ctx 'clojure.core/seq)
              (some-> (sequence-emptiness-contexts ctx source) rseq vec))
        not-empty (when (and (proofs/stable-collection-callable? ctx 'clojure.core/not-empty)
                             (proofs/stable-collection-callable? ctx 'clojure.core/seq))
                    (some-> (sequence-emptiness-contexts ctx source) rseq vec))
        (next nnext) (tail-contexts ctx node)
        peek (peek-contexts ctx node)
        empty? (when (and (not some?) (stable-empty-test? ctx)
                          (= 'clojure.core/empty? (proofs/guard-symbol ctx (first (:children node)))))
                 (sequence-emptiness-contexts ctx source))
        nil))))

(defn- local-nil-equality-contexts [ctx a b]
  (cond
    (= t/nil-t (stable-local-member ctx a))
    (some-> (some-contexts ctx b) rseq vec)

    (= t/nil-t (stable-local-member ctx b))
    (when-let [[present absent] (some-contexts ctx a)]
      ;; With nil on the right, Clojure can call the left operand's equals.
      (let [members (t/members (:env ctx) (eff ctx (get-in ctx [:locals (plain-local ctx a)])))
            exact? (every? #(or (finite-value? %) (:fixed-int? %) (:int-range %)
                                (#{:string :boolean :double} (:name %)))
                           members)]
        [(if exact? absent ctx) present]))))

(declare ^:private stable-protocol-name ^:private directly-implements-protocol?)
(declare ^:private exact-class-object ^:private known-object-class
         ^:private java-optional-facts)

(defn- class-instance-parts [ctx ^Class target node leaf]
  (cond
    (= :never (:t leaf)) [nil nil]
    (or (= :nil (:t leaf)) (.isPrimitive target)) [nil leaf]
    (= Object target) [(t/non-nil-leaf leaf) (when (t/may-be-nil-leaf? leaf) t/nil-t)]
    :else
    (if-let [^Class actual (known-object-class ctx node leaf)]
      (if (.isAssignableFrom target actual) [leaf nil] [nil leaf])
      (let [class-name (.getName target)
            [positive negative] (instance-parts ctx class-name leaf)]
        (if (and positive (#{:int :double} (:name (t/class-type class-name))))
          [{:t :class :name class-name} negative]
          [positive negative])))))

(defn- class-instance-result [ctx target node input]
  (let [members (t/read-members (:env ctx) (eff ctx input))
        parts (when target (map #(class-instance-parts ctx target node %) members))]
    (t/with-assumption
     (cond
       (= t/never input) t/never
       (or (every? #(= :nil (:t %)) members) (and target (not-any? first parts))) (t/lit false)
       (and target (not-any? second parts)) (t/lit true)
       :else (t/prim :boolean))
     (t/assumption input))))

(def ^:private reduced-class (t/class-type "clojure.lang.Reduced"))

(defn- reduced-value-parts [ctx member]
  (let [env (:env ctx)]
    ;; Reduced is final and does not implement the collection or callable interfaces.
    (if (or (#{:map :map-of :coll :atom :fn} (:t member))
            (and (= :prim (:t member)) (not (t/sub? env reduced-class (t/prim (:name member))))))
      [t/never member]
      (guards/split env [:class (:name reduced-class)] member))))

(defn- runtime-class-subject [ctx expression]
  (when (and (= :list (:op expression)) (= 2 (count (:children expression)))
             (empty? (:directives expression)) (not (env/tag-node expression)))
    (let [[head value] (:children expression)]
      (when (or (= 'clojure.core/class (proofs/stable-proof-head ctx expression))
                (and (= '.getClass (proofs/builtin-head ctx expression))
                     (empty? (:directives head)) (not (env/tag-node head))))
        value))))

(defn- class-instance-operands [ctx head args]
  (when (and head (not (:guards-disabled? ctx)))
    (cond
      (and (= 2 (count args))
           (#{".isInstance" ".isAssignableFrom"} (name head))
           (or (not (namespace head)) (= "java.lang.Class" (java-static? ctx head))))
      ;; Only the argument's runtime class identifies the tested value.
      ;; Reversing the operands changes the test.
      (if (= ".isInstance" (name head))
        args
        (when-let [subject (runtime-class-subject ctx (second args))]
          [(first args) subject]))

      (= '. head)
      (let [[receiver member & trailing] args
            [method & operands] (if (= :list (:op member)) (:children member) (cons member trailing))]
        (when (and (#{'isInstance 'isAssignableFrom} (:val method)) (= 1 (count operands))
                   (not (dot-static-class ctx receiver)))
          (if (= 'isInstance (:val method))
            [receiver (first operands)]
            (when-let [subject (runtime-class-subject ctx (first operands))]
              [receiver subject])))))))

(defn- class-instance-contexts [ctx receiver subject]
  (when-not (:guards-disabled? ctx)
    (let [env (:env ctx)
          receiver-type (quietly ctx receiver)
          class-name (:java-class-target (t/remove-nil env receiver-type))]
      (if-let [target (some-> class-name t/load-class)]
        (refine-path ctx subject #(class-instance-parts ctx target subject %))
        (cond
          (contains? (:source-class-names env) class-name)
          (refine-path ctx subject #(instance-parts ctx class-name %))

          ;; A dependency can be absent from the checker's classpath.
          ;; Keep the base contract for inherited methods, but it cannot
          ;; rule out additional methods on the tested class.
          (and class-name (:reason (t/load-class-info class-name)))
          (refine-path ctx subject
                       (fn [leaf]
                         [(when-not (#{:nil :never} (:t leaf))
                            (cond-> (t/non-nil-leaf leaf)
                              (and (= :class (:t leaf)) (not (final-value-class leaf)))
                              (assoc ::unresolved-instance class-name)))
                          leaf])))))))

(defn- optional-test-operand [ctx head args]
  (when (and head (not (:guards-disabled? ctx)))
    (let [[receiver member & extra] args
          operation (case (name head)
                      ".isPresent" :present
                      ".isEmpty" :empty
                      nil)]
      (cond
        (and operation receiver (nil? member)
             (or (simple-symbol? head) (= "java.util.Optional" (java-static? ctx head))))
        [receiver operation]

        (and (= '. head) member (empty? extra) (not (dot-static-class ctx receiver)))
        (let [[method & operands] (if (= :list (:op member)) (:children member) [member])]
          (when (empty? operands)
            (case (:val method)
              isPresent [receiver :present]
              isEmpty [receiver :empty]
              nil)))))))

(defn- optional-test-contexts [ctx [receiver operation]]
  (when-let [branches
             (refine-path ctx receiver
                          (fn [leaf]
                            (if-let [{:keys [presence value]} (java-optional-facts ctx leaf)]
                              (let [present (assoc (dissoc leaf :platform) :java-optional {:presence :present :value value})
                                    empty (assoc (dissoc leaf :platform) :java-optional {:presence :empty :value t/never})]
                                [(when-not (= :empty presence) present) (when-not (= :present presence) empty)])
                              (if (= :nil (:t leaf)) [nil nil] [leaf leaf]))))]
    (if (= :empty operation) (vec (rseq branches)) branches)))

(defn- objects-static-call [ctx node]
  (when (= :list (:op node))
    (let [head (:val (first (:children node)))
          head-name (when (symbol? head) (name head))]
      (when (and (#{"." "isNull" "nonNull" "requireNonNull" ".isNull" ".nonNull" ".requireNonNull"} head-name)
                 (= head (proofs/builtin-head ctx node)))
        (let [operands (rest (:children node))
              [receiver member & trailing] operands
              [method target args] (cond
                                     (qualified-symbol? head) [head-name nil operands]
                                     (= '. head) (if (= :list (:op member))
                                                  (when (empty? trailing)
                                                    [(some-> member :children first :val str) receiver (rest (:children member))])
                                                  [(str (:val member)) receiver trailing])
                                     (str/starts-with? head-name ".") [(subs head-name 1) receiver (rest operands)])]
          (when (and (#{"isNull" "nonNull" "requireNonNull"} method)
                     (= "java.util.Objects" (if target (dot-static-class ctx target) (java-static? ctx head))))
            [method args]))))))

(defn- objects-null-test [ctx node]
  (let [[method [value & extra]] (objects-static-call ctx node)]
    (when (and (#{"isNull" "nonNull"} method) value (empty? extra))
      [method value])))

(defn- objects-success-context [ctx node]
  (let [[method args] (objects-static-call ctx node)]
    (if (and (= "requireNonNull" method) (#{1 2} (count args)))
      (or (first (some-contexts ctx (first args))) ctx)
      ctx)))

(defn- string-search-operands [ctx node]
  (when (and (= :list (:op node))
             (empty? (:directives node)) (not (env/tag-node node)) (not (:guards-disabled? ctx)))
    (let [[head haystack needle] (:children node)]
      (when (and (empty? (:directives head)) (not (env/tag-node head)))
        (when-let [haystack (string-search-operand ctx haystack)]
          (when-let [needle (if (and (= :char (:op needle)) (char? (:val needle))
                                     (empty? (:directives needle)) (not (env/tag-node needle)))
                              [:literal (str (:val needle))]
                              (string-search-operand ctx needle))]
            [haystack needle]))))))

(defn- string-search-context [ctx test operator]
  ;; Both outcomes require a completed search. A miss still dereferences
  ;; the receiver and the substring, but says nothing about containment.
  (let [args (rest (:children test))]
    (if (and (or (= 2 (count args))
                 (and (= 3 (count args))
                      (#{'clojure.string/index-of 'clojure.string/last-index-of} operator)))
             (not (:guards-disabled? ctx)) (not (:enclosing-source-class ctx))
             (= operator (proofs/stable-proof-head ctx test))
             (proofs/stable-collection-callable? ctx operator))
      (reduce (fn [ctx arg]
                (let [local (plain-local ctx arg)]
                  (if (and local (not (env/tag-node arg))
                           (t/nilable? (:env ctx) (get-in ctx [:locals local])))
                    (or (first (some-contexts ctx arg)) ctx)
                    ctx)))
              ctx args)
      ctx)))

(defn- substring-test-contexts [ctx test operator]
  (let [bounded? (and (= 4 (count (:children test)))
                      (#{'clojure.string/index-of 'clojure.string/last-index-of} operator))]
    (when-let [pair (when (and (or bounded? (= 3 (count (:children test))))
                               (= operator (proofs/guard-symbol ctx (first (:children test))))
                               (proofs/stable-collection-callable? ctx operator))
                      (string-search-operands ctx test))]
      (let [position (case operator
                       clojure.string/starts-with? :prefix
                       clojure.string/ends-with? :suffix
                       nil)
            facts (::substring-facts ctx)]
        [(when-not (contains? facts [pair :absent])
           (update ctx ::substring-facts (fnil into #{})
                   (cond-> [[pair :present]] position (conj [pair position]))))
         ;; A bounded miss cannot rule out matches outside the searched range.
         (cond
           bounded? ctx
           position (when-not (contains? facts [pair position]) ctx)
           :else (when-not (contains? facts [pair :present])
                   (update ctx ::substring-facts (fnil conj #{}) [pair :absent])))]))))

(defn- boolean-cast-preserves-truth? [env type]
  (every? (fn [member]
            (case (:t member)
              (:lit :nil :never :coll :map :map-of :fn :atom :volatile) true
              :prim (not= :boolean (:name member))
              :class (when-let [^Class cls (t/load-class (:name member))]
                       (not (.isAssignableFrom cls Boolean)))
              false))
          (t/members env type)))

(defn- boolean-cast-contexts [ctx node]
  (when (or (literal-node? node)
            (and (= 'seq (proofs/builtin-head ctx node)) (= 2 (count (:children node)))
                 (proofs/stable-collection-callable? ctx 'clojure.core/seq))
            (when-let [{:keys [type path]} (stable-path ctx node)]
              (when-let [type (projected-type ctx type path)]
                (boolean-cast-preserves-truth? (:env ctx) type))))
    (narrow ctx node)))

(defn- local-truth-branch [ctx local truthy?]
  (let [env (:env ctx)
        type (eff ctx (get-in ctx [:locals local]))
        narrowed (truth-part env type truthy?)]
    (when-not (= t/never narrowed)
      (let [branch (remember-refinement ctx (assoc-in ctx [:locals local] narrowed)
                                        {:local local :type type :path []}
                                        (if truthy? :truthy :falsey))]
        (if (and (not truthy?) (= t/nil-t narrowed))
          (clear-absent-bindings branch local)
          branch)))))

(declare ^:private saved-predicate-plan)

(defn- bound-predicate-plan [ctx f]
  (when (and (= :sym (:op f)) (empty? (:directives f)) (not (env/tag-node f))
             (not (:guards-disabled? ctx)))
    (if-let [local (plain-local ctx f)]
      (saved-predicate-plan ctx (local-type ctx local))
      (when-let [sym (proofs/guard-symbol ctx f)]
        (when (#{'clojure.core/comp 'clojure.core/complement 'clojure.core/every-pred 'clojure.core/partial}
               (get-in (env/unique-var-initializer (:env ctx) sym) [:combinator-initializer :operator]))
          (saved-predicate-plan ctx (var-type ctx sym)))))))

(defn- composed-predicate-contexts [ctx test subject]
  (let [f (first (:children test))]
    (when (and (= :list (:op test)) (empty? (:directives test)) (not (env/tag-node test))
               (not (:guards-disabled? ctx)))
      (when-let [split (cond
                         (and (= :list (:op f)) (#{'comp 'complement 'partial} (proofs/builtin-head ctx f)))
                         (filter-splitter ctx f)

                         :else
                         (when-let [plan (bound-predicate-plan ctx f)]
                           #(guards/split (:env ctx) plan %)))]
        (refine-path ctx subject #(mapv (fn [part] (when-not (= t/never part) part)) (split %)))))))
