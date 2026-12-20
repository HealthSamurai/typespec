(in-ns 'typespec.check)

(defn- return-type-without-arity [{:keys [t arities ret]}]
  (when (and (= :fn t) (empty? arities) ret (not= :unknown (:t ret)))
    ret))

(defn- callback-argument-mismatch [ctx {:keys [params rest] :as arity} args without-nil?]
  (let [env (:env ctx)]
    (loop [remaining (seq (compared-arguments ctx arity args)), fixed (seq params), i 0]
      (when remaining
        (let [actual (first remaining)
              expected (if fixed (first fixed) rest)]
          (if (and expected (let [effective (eff ctx actual)]
                              (not (t/sub? env (if without-nil? (t/remove-nil env effective) effective) expected))))
            [actual expected i]
            (recur (next remaining) (next fixed) (inc i))))))))

(defn- report-callback-input! [ctx at label site actual expected nil-match]
  (let [checked (when-not nil-match (t/sub-result (:env ctx) (eff ctx actual) expected))]
    (cond
      nil-match
      (do (report-nullable-local! ctx site actual (str (or label (parse/unparse at)) " takes " (show-ref ctx expected)
                                                ", but may get nil: " (show-ref ctx actual)))
          (unknown-at ctx site t/unknown :callback-argument-mismatch nil))
      (= :inconclusive (:status checked))
      (let [[code msg extra] (incomplete-problem ctx actual expected checked)]
        (report! ctx site code msg extra)
        (if-let [origin (:unknown-origin extra)] (t/with-unknown-source t/unknown origin) t/unknown))
      :else
      (do (report! ctx site "TSP2345" (str (or label (parse/unparse at)) " takes " (show-ref ctx expected)
                                           ", but gets " (show-ref ctx actual)))
          (unknown-at ctx site t/unknown :callback-argument-mismatch nil)))))

(defn- callback-mismatch-result [ctx at label fits arity args sites nil-match]
  (let [[actual expected i] (callback-argument-mismatch ctx arity args false)
        problem (report-callback-input! ctx at label (or (nth sites i nil) at) actual expected nil-match)
        env (:env ctx)
        param (fn [ar j] (nth (:params ar) j (:rest ar)))]
    ;; A failed argument must not conceal a later independent mismatch.
    ;; For overloads only report a later slot if every domain there is
    ;; contained in the selected one. Keep the origin only on agreement.
    (loop [j (inc i), remaining (seq (drop (inc i) args)), result problem]
      (if-not remaining
        result
        (let [actual (first remaining)
              expected (param arity j)
              effective (eff ctx actual)
              result (cond
                       (or (nil? expected) (t/sub? env effective expected)) result
                       (and sites (every? #(when-let [other (param % j)] (t/sub? env other expected)) fits))
                       (let [nullable? (and (t/nilable? env effective) (t/sub? env (t/remove-nil env effective) expected))
                             issue (report-callback-input! ctx at label (or (nth sites j nil) at) actual expected nullable?)]
                         (if (= (t/unknown-source result) (t/unknown-source issue)) result t/unknown))
                       :else t/unknown)]
          (recur (inc j) (next remaining) result))))))

(defn- apply-type
  "Result of calling a function type with these argument types; mismatches use argument sites when available."
  [ctx ftype arg-types at label & [require-match? sites]]
  (if (= :all (:t ftype))
    (call-generic ctx at (or label (parse/unparse at)) ftype nil arg-types)
    (if-let [fits (seq (matching-arities ftype (count arg-types)))]
      (let [env (:env ctx)
            arg-types (normalize-binding-args ctx fits arg-types sites at)
            matches (if (next fits)
                      (seq (remove #(callback-argument-mismatch ctx % arg-types false) fits))
                      (when-not (callback-argument-mismatch ctx (first fits) arg-types false) fits))]
        (if matches
          (let [vague? (and (next matches) (some #(#{:unknown :any} (:t (t/resolve-t env %))) arg-types))
                arity (if vague? (last matches) (first matches))
                multiple? (and (::t/written-overloads (meta ftype)) (next matches))
                result (cond
                         multiple? (written-overload-result ctx at matches arg-types vague?)
                         (ambiguous-overload-return? vague? matches arity) t/unknown
                         :else (or (specialize-call-return ctx at arity arg-types nil) t/unknown))]
            (if (and (never-type? env result)
                     (if multiple?
                       (not-every? #(call-arguments-proved? ctx % at (repeat at) arg-types) matches)
                       (not (call-arguments-proved? ctx arity at (repeat at) arg-types))))
              (t/unknown-from :unproved-never)
              result))
          (or (split-unary-overload ctx at ftype fits (repeat at) arg-types)
              (let [nil-match (first (remove #(callback-argument-mismatch ctx % arg-types true) fits))
                    arity (or nil-match (last fits))
                    problem (callback-mismatch-result ctx at label fits arity arg-types sites nil-match)]
                (if require-match? problem (uncertain-call-return ctx (:ret arity)))))))
      (if (seq (:arities ftype))
        (let [[input definitely-empty? lazy?] (when (empty? arg-types) (::empty-reduce ctx))]
          (report! ctx at "TSP2554"
                   (str (or label (parse/unparse at)) " is called with " (count arg-types) " argument(s)"
                        (when lazy? " when the result is realized")
                        (when input (if definitely-empty? " because the input is empty" " if the input is empty")))
                   (when input
                     (cond-> {:reasons #{(if definitely-empty? :empty-input :possibly-empty-input)}}
                       (and (:pos input) (not (:synthetic input)))
                       (assoc :related [{:file (get-in ctx [:file :file]) :pos (:pos input)
                                         :message (if lazy?
                                                    "reductions without an initial value calls the reducer with no arguments when an empty input is realized"
                                                    "reduce without an initial value calls the reducer with no arguments on empty input")}]))))
          t/unknown)
        (if (= :unknown (:t ftype))
          (located-unknown-result ftype)
          (or (return-type-without-arity ftype) t/unknown))))))

(defn- checked-sequence-position [ctx node label input index]
  (let [input (eff ctx input)]
    (cond
      (= t/never input) t/never
      (not (proofs/stable-collection-callable? ctx (sequence-position-var index))) t/unknown
      :else (if-let [bad (invalid-seq-source ctx input)]
              (report! ctx node "TSP2345" (str label " cannot read a position from " (t/show bad)))
              (sequence-position-type ctx input index)))))

(defn- composed-sequence-result [ctx arg operator source]
  (cond
    (= t/never source) t/never
    (not (proofs/stable-collection-callable? ctx operator)) t/unknown
    (invalid-seq-source ctx (eff ctx source))
    (let [bad (invalid-seq-source ctx (eff ctx source))]
      (report! ctx arg "TSP2345" (str (name operator) " cannot sequence " (t/show bad)))
      t/unknown)
    :else
    (case operator
      clojure.core/fnext (sequence-position-type ctx source 1)
      clojure.core/nnext (sequence-tail ctx source 2 true)
      (let [inner (sequence-position-type ctx source 0)]
        (if (= operator 'clojure.core/ffirst)
          (or (checked-sequence-position ctx arg "ffirst" inner 0) t/unknown)
          (if-let [bad (invalid-seq-source ctx (eff ctx inner))]
            (do (report! ctx arg "TSP2345" (str "nfirst cannot sequence " (t/show bad))) t/unknown)
            (sequence-tail ctx inner 1 true)))))))

(defn- incompatible-map-entry? [env member vector-literal?]
  (let [possible-entry? (or (and (= :prim (:t member)) (#{:vector :coll} (:name member)))
                            (and (= :coll (:t member)) (#{nil :vector} (:kind member))
                                 (not (:jvm-class member))))]
    (and (not (#{:nil :never} (:t member)))
         (not (:map-entry? member))
         (or vector-literal? (not possible-entry?))
         (= :mismatch (:status (t/sub-result env member builtins/map-entry-input-type))))))

(defn- checked-entry-position [ctx node label input index]
  (let [env (:env ctx)
        input (eff ctx input)
        members (t/members env input)
        vector-literal? (and (= :vector (:op node)) (empty? (:directives node)) (not (env/tag-node node)))
        bad (first (filter #(incompatible-map-entry? env % vector-literal?) members))]
    (cond
      (= t/never input) t/never
      (:guards-disabled? ctx) t/unknown
      bad (do (report! ctx node "TSP2345" (str label " expects a Map.Entry, got " (t/show bad))) t/unknown)
      (t/nilable? env input)
      (do (report! ctx node "TSP2531" (str label " may receive a nil Map.Entry")) t/unknown)
      (every? #(or (:map-entry? %) (:java-entry-fields %) (:java-entry-items %)) members)
      (positional-type ctx input index (map entry-positions members))
      :else t/unknown)))

(defn- entry-access [ctx node label index]
  (let [[arg :as args] (args-of node)
        inputs (mapv #(infer ctx %) args)]
    (if (= 1 (count inputs))
      (checked-entry-position ctx arg label (first inputs) index)
      (do (report! ctx node "TSP2554" (str label " expects one argument")) t/unknown))))

(defn- noncallable-scalar? [ty]
  (case (:t ty)
    :nil true
    :lit (not (ifn? (:val ty)))
    :prim (contains? #{:string :int :double :boolean} (:name ty))
    :union (every? noncallable-scalar? (:types ty))
    false))

(defn- refine-unary-result [ctx input fallback refine]
  (t/with-assumption
   (if (and (#{:lit :nil} (:t input)) (not (:platform input)))
     (t/union (or (refine input) fallback))
     (apply t/union
            (map #(if (= t/never %) t/never (or (refine %) fallback))
                 (t/members (:env ctx) (eff ctx input)))))
   (t/assumption input)))

(defn- fixed-int-result [member]
  (let [[yes no] (guards/fixed-integer-parts member)]
    (cond
      (= t/never yes) (t/lit false)
      (= t/never no) (t/lit true))))

(defn- parsed-string-member [parse result-type member]
  (when (and (= :lit (:t member)) (string? (:val member)))
    (if-some [value (parse (:val member))]
      (result-type value)
      t/nil-t)))

(defn- parsed-double-type [value]
  (if (Double/isNaN (double value)) (t/prim :double) (t/lit value)))

(defn- integer-literal-result [predicate {:keys [t val platform int-range]}]
  (when-not platform
    (cond
      (and (= :lit t) (integer? val)) (t/lit (predicate val))
      (and int-range (= (inc' (first int-range)) (second int-range)))
      (t/lit (predicate (first int-range))))))

(defn- literal-nil-test [matches-nil? {:keys [t platform]}]
  (when (and (#{:nil :lit} t) (not platform))
    (t/lit (= matches-nil? (= :nil t)))))

(def ^:private unary-callback-refiners
  {'int? fixed-int-result
   'even? (partial integer-literal-result even?)
   'odd? (partial integer-literal-result odd?)
   'nil? (partial literal-nil-test true)
   'some? (partial literal-nil-test false)
   'identity identity
   'parse-long (fn [member]
                 ;; nil input throws before parse-long can return. Its argument
                 ;; diagnostic is already emitted by the call checker.
                 (cond
                   (= :nil (:t member)) t/never
                   (= :fits-long (:decimal-text member)) t/fixed-integer-type
                   (= :positive-may-overflow (:decimal-text member))
                   (t/union (t/fixed-integer-predicate-range 'pos-int?) t/nil-t)
                   :else (parsed-string-member parse-long t/lit member)))
   'parse-double (fn [member]
                   (cond
                     (= :nil (:t member)) t/never
                     ;; Even an overflowing decimal parses to an infinity.
                     (:decimal-text member) (t/prim :double)
                     :else (parsed-string-member parse-double parsed-double-type member)))
   'parse-boolean (partial parsed-string-member parse-boolean t/lit)
   'parse-uuid (partial parsed-string-member parse-uuid (constantly (t/prim :uuid)))})

(defn- core-callback-head [ctx node supported]
  (when (= :sym (:op node))
    (let [head (t/core-name (:file ctx) (:val node))]
      (when (and (supported head) (empty? (:directives node)) (not (env/tag-node node)))
        (let [operator (proofs/guard-symbol ctx node)]
          (when (and (= (symbol "clojure.core" (name head)) operator)
                     (proofs/stable-proof-var? (:env ctx) operator))
            head))))))

(defn- core-callback-refiner [ctx node]
  (when-let [head (core-callback-head ctx node unary-callback-refiners)]
    (let [dependencies (case head
                         even? '[clojure.core/integer?]
                         odd? '[clojure.core/even? clojure.core/integer? clojure.core/not]
                         [])]
      (when (or (empty? dependencies)
                (and (not (:guards-disabled? ctx))
                     (every? #(proofs/stable-collection-callable? ctx %) dependencies)))
        (unary-callback-refiners head)))))

(defn- refine-callback-result [ctx node inputs result]
  (if-let [refine (when (= 1 (count inputs)) (core-callback-refiner ctx node))]
    (refine-unary-result ctx (first inputs) result refine)
    result))

(defn- assoc-callback-result [ctx node inputs]
  (when (core-callback-head ctx node #{'assoc})
    (assoc-call ctx node (parse/unparse node) (repeat (count inputs) node) inputs)))

(defn apply-fn-node [ctx fnode arg-types & [require-match?]]
  (case (:op fnode)
    :kw (let [receiver (first arg-types)
              key (:val fnode)
              result (read-key ctx receiver key fnode)]
          (if (and (= :unknown (:t receiver) (:t result))
                   (= 1 (count arg-types))
                   (not (t/unknown-source result)))
            (unknown-at ctx fnode result :unknown-keyword-receiver key)
            result))
    :set (t/union (first arg-types) t/nil-t)
    (let [ty (cond
               (callback-node? ctx fnode) (infer ctx fnode (direct-callback-context arg-types false))
               (and (= :list (:op fnode)) (= 3 (count (:children fnode)))
                    (= 'partial (proofs/builtin-head ctx fnode)) (not (:guards-disabled? ctx))
                    (proofs/stable-collection-callable? ctx 'clojure.core/partial))
               (infer (assoc ctx ::partial-invocation [fnode arg-types]) fnode)
               :else (infer ctx fnode))
          ty (if (= :ref (:t ty)) (t/resolve-t (:env ctx) ty) ty)
          ty (contextual-call-target ctx ty arg-types)
          index (positional-callback-index ctx fnode)
          entry-index (when-not index (entry-callback-index ctx fnode))]
      (cond
        (some? index)
        (let [label (:val fnode)]
          (if (= 1 (count arg-types))
            (or (checked-sequence-position ctx fnode label (first arg-types) index) t/unknown)
            (do (report! ctx fnode "TSP2554" (str label " expects one argument")) t/unknown)))

        (some? entry-index)
        (let [label (:val fnode)]
          (if (= 1 (count arg-types))
            (checked-entry-position ctx fnode label (first arg-types) entry-index)
            (do (report! ctx fnode "TSP2554" (str label " expects one argument")) t/unknown)))

        (and (noncallable-scalar? ty) (not-any? #{t/never} arg-types))
        (do (report! ctx fnode "TSP2345" (str "callback expects a callable value, got " (t/show ty)))
            t/unknown)

        :else
        (let [result (or (assoc-callback-result ctx fnode arg-types)
                         (if (and (= :fn (:t ty)) (::t/native-closure (meta ty)))
                           (apply-type ctx ty arg-types fnode nil require-match?)
                           (let [label (parse/unparse fnode)]
                             (or (callable-data-result ctx fnode fnode label ty
                                                       (repeat (count arg-types) fnode) arg-types)
                                 (apply-type ctx ty arg-types fnode label require-match?)))))]
          (refine-callback-result ctx fnode arg-types result))))))

(defn- function-shape [ctx ty]
  (let [ty (t/resolve-t (:env ctx) (eff ctx ty))]
    (when (and (= :fn (:t ty)) (seq (:arities ty)) (not-any? :kwargs (:arities ty)))
      ty)))

(defn- unchecked-hof! [ctx node label reason & [origin]]
  (apply report! ctx node "TSP210-01" (str label " (" (name reason) ")")
         :severity (if (:strict (:opts ctx)) :error :warning)
         :reasons #{reason}
         (when (and origin (#{:unknown :atom-content :unsupported-function} reason) (not coverage/*state*)) [:unknown-origin origin])))

(defn- record-member? [env member]
  (or (:record member) (source-record-member? env member)))

(defn- noncallable-record [env members]
  (some #(when (and (record-member? env %) (not (t/sub? env % (t/class-type "clojure.lang.IFn")))) %)
        members))

(defn- report-record-call! [ctx node record]
  (report! ctx node "TSP2345"
           (str "record " (or (get-in record [:record :class]) (:name record))
                " cannot be called as a function")))

(defn- check-composable! [ctx node ty label]
  (let [env (:env ctx)
        ty (t/resolve-t env ty)]
    (if-let [record (noncallable-record env (t/members env ty))]
      (report-record-call! ctx node record)
      (if (or (= :nil (:t ty))
              (#{:string :int :double :number :boolean} (:name (if (= :lit (:t ty)) (t/lit-prim (:val ty)) ty))))
        (report! ctx node "TSP2345" (str label " expects a function, got " (t/show ty)))
        (unchecked-hof! ctx node (str label ": function signature not checked")
                        (if (= :unknown (:t ty)) :unknown :unsupported-function)
                        (unknown-leaf-origin ty))))))

(defn- disjoint-scalars? [env a b]
  (let [scalar (fn [ty]
                 (case (:t ty)
                   :nil :nil
                   :lit (:name (t/lit-prim (:val ty)))
                   :prim (:name ty)
                   nil))
        domains #{:nil :string :keyword :symbol :boolean :number :int :double}
        numeric #{:number :int :double}]
    (every? (fn [b]
              (let [left (scalar a) right (scalar b)]
                (or (and (= :lit (:t a) (:t b)) (not= (:val a) (:val b)))
                    (and (domains left) (domains right) (not= left right)
                         (not (and (numeric left) (numeric right)))))))
            (t/members env b))))

(defn- comp-member [ctx stage fits input]
  ;; Earlier overloads may apply to part of a broad input. Keep their results
  ;; until an overload covers the entire input, without assuming disjoint maps.
  (let [env (:env ctx)
        param #(or (first (:params %)) (:rest %))]
    (loop [[a & more] fits returns [] unchecked #{}]
      (cond
        (= :never (:t input)) {:type t/never}
        (nil? a) (cond-> {:reasons unchecked}
                   (contains? unchecked :unknown) (assoc :unknown-origin (unknown-leaf-origin input)))
        :else
        (let [expected (param a)
              result (t/sub-result env input expected)]
          (if (= :proved (:status result))
            (if (= :any (:t input))
              {:type (apply t/union (map :ret fits))}
              (if-let [ret (specialize-call-return ctx stage a [input] nil)]
                {:type (apply t/union (conj returns ret))}
                {:reported? true}))
            (recur more
                   (cond-> returns
                     (not (or (and (= :mismatch (:status result))
                                   (or (and (= :lit (:t input)) (not (:ambiguous-number-box? input)))
                                       (and (= :double (:name input))
                                            (t/sub? env expected t/integer-type))))
                              (disjoint-scalars? env input expected)))
                     (conj (:ret a)))
                   (into unchecked (:reasons result)))))))))

(defn- report-comp-arity! [ctx stage]
  (report! ctx stage "TSP2554" "comp: every function except the rightmost must accept one argument"))

(defn- comp-link [ctx stage ftype input]
  (if-let [fits (seq (matching-arities ftype 1))]
    (let [input (eff ctx input)
          input (if (= :seq (:kind input)) (first (normalize-binding-args ctx fits [input] nil stage)) input)
          parts (mapv #(comp-member ctx stage fits %) (t/members (:env ctx) input))]
      (if-let [failure (first (remove :type parts))]
        (when-not (:reported? failure)
          (if-let [reason (first (sort (:reasons failure)))]
            (let [origin (:unknown-origin failure)]
              (unchecked-hof! ctx stage "comp: input compatibility not checked" reason
                              (when (and origin (every? #(or (:type %) (= origin (:unknown-origin %))) parts))
                                origin)))
            (report! ctx stage "TSP2345"
                     (str "comp: " (show-ref ctx input) " is not accepted by " (t/show ftype)))))
        (apply t/union (map :type parts))))
    (report-comp-arity! ctx stage)))

(defn- literal-set-members [node]
  (when (and (= :set (:op node)) (empty? (:directives node)) (not (env/tag-node node))
             (every? literal-node? (:children node)))
    (mapv :val (:children node))))

(defn- same-sorted-number? [left right]
  (and (number? left) (number? right)
       (try (zero? (compare left right))
            (catch ArithmeticException _ false))))

(defn- sorted-set-member? [member]
  (= "clojure.lang.PersistentTreeSet" (:jvm-class member)))

(defn- preserve-set-implementation [result source]
  (if (#{"clojure.lang.PersistentHashSet" "clojure.lang.PersistentTreeSet"} (:jvm-class source))
    (merge result (select-keys source [:jvm-class :custom-comparator?]))
    result))

(defn- set-call-result [ctx values input & [not-found source]]
  (let [env (:env ctx)
        not-found (or not-found t/nil-t)
        by-value (zipmap values (map literal-type values))]
    (t/with-assumption
     (apply t/union
            (for [member (mapcat expand-boolean (t/members env (eff ctx input)))]
              (case (:t member)
                :never t/never
                (:nil :lit)
                (or (get by-value (:val member))
                    (when (and (sorted-set-member? source) (number? (:val member)))
                      (some #(when (same-sorted-number? % (:val member)) (get by-value %)) values))
                    not-found)
                (apply t/union not-found
                       (remove #(disjoint-scalars? env member %) (vals by-value))))))
     (t/assumption input))))

(defn- typed-set-call-result [ctx ty input & [not-found]]
  (let [env (:env ctx)
        values (when (sorted-set-member? ty) (fixed-set-values env ty))]
    (cond
      (= t/never input) t/never
      values (set-call-result ctx values input not-found ty)
      :else
      (let [inputs (t/members env (eff ctx input))
            possible? (fn [stored]
                        (or (:custom-comparator? ty)
                            (some #(or (not (disjoint-scalars? env % stored))
                                       (and (sorted-set-member? ty)
                                            (same-sorted-number? (:val %) (:val stored))))
                                  inputs)))]
        (t/with-assumption
         (apply t/union (or not-found t/nil-t)
                (filter possible? (t/members env (or (:of ty) t/unknown))))
         (or (t/assumption ty) (t/assumption input)))))))

(defn- composition-projection [ctx node ty]
  (let [index (positional-callback-index ctx node)
        values (literal-set-members node)
        members (when (#{:coll :map :map-of :prim :union} (:t ty))
                  (seq (t/members (:env ctx) ty)))]
    (cond
      values {:kind :set :values values}
      (or (and (= :coll (:t ty)) (= :set (:kind ty))) (= (t/prim :set) (t/strip ty)))
      {:kind :typed-set :type ty}
      (and members (every? vector-member? members)) {:kind :vector-lookup :type ty}
      (and members (spread-map-target? members) (not-any? #(record-member? (:env ctx) %) members))
      (cond-> {:kind :map-lookup :type ty}
        (identical? node (::mapped-lookup ctx)) (assoc :lookup-proof (::lookup-proof ctx)))
      (and (= :lit (:t ty)) (keyword? (:val ty))) {:kind :key :key (:val ty)}
      (some? index) {:kind :position :index index :label (parse/unparse node)})))

(defn- composition-stage [ctx node ty]
  (let [ty (t/resolve-t (:env ctx) (eff ctx ty))]
    (or (composition-projection ctx node ty)
        (when-let [result (return-type-without-arity ty)]
          {:kind :return-only :type result})
        (if (= :all (:t ty))
          {:kind :generic :type ty :label (parse/unparse node)}
          (if-let [shape (function-shape ctx ty)]
            {:kind :function :type shape}
            (do (check-composable! ctx node ty "comp")
                (when (unknown-leaf-origin ty)
                  {:kind :opaque :type (located-unknown-result ty)})))))))

(defn- guarded-lookup-result [ctx proof result]
  (cond
    (= :truthy proof) (truth-part (:env ctx) result true)
    ;; When re-iteration is unproved, neither assume the lookup succeeds
    ;; nor turn a potential miss into a definite type error.
    (and proof (not= t/never (truth-part (:env ctx) result false))) (located-unknown-result proof)
    :else result))

(defn- composition-step [ctx node {:keys [kind values key index label type entry? lookup-proof]} input default]
  (case kind
    (:vector-lookup :map-lookup)
    (if (= t/never input)
      t/never
      (do
        ;; The entry signature checks a caller's index. For a later vector
        ;; stage also report an unproved index passed by the preceding stage.
        (when (and (= :vector-lookup kind) (not entry?)
                   (= :inconclusive (:status (t/sub-result (:env ctx) (eff ctx input) (t/prim :int)))))
          (assignable! ctx node input (t/prim :int)))
        (guarded-lookup-result ctx lookup-proof
                               (callable-data-result ctx node nil "comp" type [node] (cond-> [input] default (conj default))))))
    :set (set-call-result ctx values input)
    :typed-set (typed-set-call-result ctx type input)
    :key (read-key ctx (eff ctx input) key node (or default t/nil-t) nil)
    :position (checked-sequence-position ctx node (str "comp: " label) input index)
    :return-only (if (= t/never input) t/never (t/with-assumption type (t/assumption input)))
    :generic (if (= t/never input)
               t/never
               (let [ret (call-generic ctx node (str "comp: " label) type nil [input])]
                 (when-not (:generic-failure ret) ret)))
    :function (comp-link ctx node type input)))

(defn- run-composition
  ([ctx node steps input] (run-composition ctx node steps input nil))
  ([ctx node steps input default]
   (loop [[step & more] steps, ty input, default default]
     (if (and step ty)
       (recur more (composition-step ctx node step ty default) nil)
       ty))))

(def ^:private positional-composition-input
  (t/union t/seqable-type (t/prim :coll)))

(defn- composition-entry [projection]
  (when-let [params (case (:kind projection)
                     :position [[positional-composition-input]]
                     (:key :map-lookup) [[t/any] [t/any t/any]]
                     :vector-lookup [[(t/prim :int)]]
                     (:set :typed-set) [[t/any]]
                     nil)]
    (let [projection (cond-> projection (= :vector-lookup (:kind projection)) (assoc :entry? true))]
      {:t :fn :arities (mapv #(hash-map :params % :ret t/unknown :composition [projection]) params)})))

(defn- unary-composition-stage? [{:keys [kind type]}]
  (case kind
    :function (seq (matching-arities type 1))
    :generic (seq (matching-arities (:body type) 1))
    true))

(defn- defer-arithmetic-stage [arity]
  ;; The output depends on which overload and operands are selected at
  ;; invocation. Keep the original return type separate from the pipeline.
  (if-let [operator (::arithmetic-operator arity)]
    (-> arity
        (dissoc ::arithmetic-operator)
        (assoc :deferred-call {:op :arithmetic :operator operator :fallback (:ret arity)}))
    arity))

(defn- incompatible-deferred-stage? [ctx arities step]
  (when (and (= :function (:kind step)) (seq arities)
             (every? #(or (= (t/prim :boolean) (:ret %))
                          (and (= :arithmetic (get-in % [:deferred-call :op]))
                               (not (:composition %)))) arities))
    (let [env (:env ctx)
          fits (matching-arities (:type step) 1)]
      (every? (fn [[result param]]
                (and (= :mismatch (:status (t/sub-result env result param)))
                     (= :mismatch (:status (t/sub-result env param result)))))
              (for [a arities, result (t/members env (:ret a))
                    fit fits, param (t/members env (or (first (:params fit)) (:rest fit)))]
                [result param])))))

(defn- compose-shape [ctx inner stage supplied]
  (let [supplied (when-not (::contextual-operation (meta supplied)) supplied)
        arities (mapv defer-arithmetic-stage (:arities inner))
        result (when (empty? arities) (:ret inner))
        deferred? (some #(or (:composition %) (:deferred-call %)) arities)
        known-results? (and (seq arities)
                            (every? #(and (:ret %) (not (#{:unknown :any :never} (:t (:ret %))))) arities))
        expected (when (and (nil? supplied) inner (or (not deferred?) known-results?) (callback-node? ctx stage))
                   {:t :fn :arities [{:params [(if result (eff ctx result)
                                                  (apply t/union (map (comp #(eff ctx %) :ret) arities)))]
                                      :ret t/unknown}]})
        ty (or supplied (infer ctx stage expected))]
    (cond
      (or (= t/never inner) (= t/never ty)) t/never
      inner
      (when-let [step (composition-stage ctx stage ty)]
        (cond
          (= :opaque (:kind step)) (:type step)
          (and deferred? (not (unary-composition-stage? step))) (report-comp-arity! ctx stage)
          ;; Position lookups reject both booleans. Function links must
          ;; allow consumers accepting just one of true and false.
          (and deferred? (= :position (:kind step))
               (every? #(= (t/prim :boolean) (:ret %)) arities))
          (composition-step ctx stage step (t/prim :boolean) nil)
          (and deferred? (incompatible-deferred-stage? ctx arities step))
          (comp-link ctx stage (:type step) (apply t/union (map :ret arities)))
          result (when-let [ret (composition-step ctx stage step result nil)] (assoc inner :ret ret))
          :else
          (let [arities (mapv (fn [arity]
                                (if (or (:composition arity) (:deferred-call arity))
                                  (let [input (:ret arity)
                                        ret (when (and input (not= t/unknown input))
                                              (probe ctx #(composition-step % stage step input nil)))]
                                    (-> arity
                                        (assoc :ret (or ret t/unknown))
                                        (update :composition (fnil conj []) step)))
                                  (when-let [ret (composition-step ctx stage step (:ret arity) nil)]
                                    (assoc (dissoc arity :map-edits ::arithmetic-operator) :ret ret))))
                              arities)]
            (when (every? some? arities) (assoc inner :arities arities))))))))

(defn- function-result [result]
  (if (#{:fn :all} (:t result))
    (vary-meta result assoc ::t/fn-instance true)
    result))

(defn- compose-functions [ctx nodes inputs]
  (let [[right & stages] (rseq nodes)
        ty (or (peek inputs) (infer ctx right))
        resolved (t/resolve-t (:env ctx) (eff ctx ty))
        entry (composition-entry (composition-projection ctx right resolved))]
    (cond
      (= t/never ty) (do (when-not inputs (run! #(infer ctx %) (butlast nodes))) t/never)
      (not (seq stages))
      ;; Unary comp returns the original object, including callable data.
      ;; Keep the projection's call signature without inventing a closure.
      (if entry
        (let [[yes no] (guards/split (:env ctx) [:class "clojure.lang.Fn"] resolved)]
          (cond-> entry
            (= t/never yes) (vary-meta assoc ::t/fn-instance false)
            (= t/never no) (vary-meta assoc ::t/fn-instance true)))
        ty)
      :else
      (let [generic? (= :all (:t resolved))
            shape (cond
                    entry entry
                    generic? (update (:body resolved) :arities
                                     #(mapv (fn [arity]
                                              (assoc arity :ret t/unknown :composition (or (:composition arity) [])))
                                            %))
                    :else (or (function-shape ctx resolved)
                              (when (return-type-without-arity resolved) resolved)
                              (check-composable! ctx right resolved "comp")))
            composed (reduce (fn [inner [stage supplied]]
                               ;; A later stage can replace the result of the opaque call.
                               (compose-shape ctx (when-not (= :unknown (:t inner)) inner) stage supplied))
                             shape (map vector stages (if inputs (rest (rseq inputs)) (repeat nil))))]
        (if (and generic? composed (not= :unknown (:t composed)))
          ;; Instantiation checks the original parameters and result first.
          ;; The public shape carries the later stages and any partial captures.
          (function-result (assoc resolved :body composed :partial-target (or (:partial-target resolved) resolved)))
          (function-result composed))))))

(defn- partial-generic [ctx node ty args supplied]
  (let [target (or (:partial-target ty) ty)
        captured (or (:captured-args ty) [])
        state (solver/instantiate target)
        [arity & overloads] (:arities (:type state))
        remaining (max 0 (- (count (:params arity)) (count captured)))]
    (cond
      (or (nil? arity) (seq overloads) (:kwargs arity))
      (do (when-not supplied (run! #(infer ctx %) args))
          (unchecked-hof! ctx node "partial: multi-arity and generic keyword argument contracts not checked" :unsupported-function))

      (and (not (:rest arity)) (> (count args) remaining))
      (do (when-not supplied (run! #(infer ctx %) args))
          (report! ctx node "TSP2554" (str "partial: no arity accepts " (count args) " captured argument(s)")))

      :else
      (let [entries (concat (map #(hash-map :type %) captured)
                            (if supplied
                              (map #(hash-map :type %) supplied)
                              (map #(hash-map :node %) args)))
            [state types] (constrain-generic-arguments ctx state arity entries)
            issue (first (filter #(= :mismatch (:status %)) (:issues (solver/solve (:env ctx) state))))]
        (cond
          (some #{t/never} types) t/never
          issue (let [i (get-in issue [:origin :argument])
                      at (if (and (nat-int? i) (<= (count captured) i))
                           (or (nth args (- i (count captured)) nil) node)
                           node)]
                  (report! ctx at "TSP2345"
                           (str "partial: " (t/show (:left issue)) " is not assignable to " (t/show (:right issue)))))
          :else
          ;; Keep the original obligations until the remaining arguments arrive.
          ;; Captures are part of type identity so a union cannot discard them.
          (-> ty
              (assoc :partial-target target :captured-args types)
              (update-in [:body :arities 0 :params] #(vec (drop (count args) %)))))))))

(declare ^:private partial-collection-callback-context)

(defn- partial-from-shape [ctx node shape args supplied]
  (let [n (count args)
        fits (filterv #(or (:rest %) (<= n (count (:params %)))) (:arities shape))
        [invocation-node source-types] (::partial-invocation ctx)
        expected (when (and (identical? node invocation-node) (= 1 n)
                            (callback-node? ctx (first args)))
                   (let [[arity & others] (matching-arities shape (inc (count source-types)))]
                     (when (and (empty? others) (empty? (:captured-args arity)))
                       (cond
                         (identical? builtins/trampoline-arity arity) (direct-callback-context source-types false)
                         (seq source-types) (partial-collection-callback-context ctx (:deferred-call arity) source-types)))))
        inputs (or supplied
                   (if expected [(infer-with-expected ctx (first args) expected)]
                       (infer-call-arguments ctx node args fits)))
        inputs (normalize-binding-args ctx fits inputs args node)
        candidates (mapv (fn [arity] [arity (vec (arg-problems ctx arity args inputs node))]) fits)
        possible? (fn [[_ problems]] (every? #(= "TSP210-01" (first (second %))) problems))
        possible (filterv possible? candidates)
        incomplete (some (comp seq second) possible)
        rest-minimum (when (::t/dispatch (meta shape))
                       (some (fn [[a _]] (when (:rest a) (t/arity-minimum a))) possible))
        blocked (when rest-minimum
                  (into #{} (keep (fn [[a _]] (when-not (:rest a) (count (:params a)))))
                        (remove possible? candidates)))]
    (cond
      (empty? fits) (report! ctx node "TSP2554" (str "partial: no arity accepts " n " captured argument(s)"))
      (empty? possible)
      (doseq [[at [code message extra]] (second (apply min-key (comp count second) candidates))]
        (apply report! ctx at code message (mapcat identity extra)))
      (some #(> % rest-minimum) blocked)
      (unchecked-hof! ctx node "partial: residual dispatch not checked" :unsupported-function)
      :else
      (let [origin (when (and incomplete (every? (comp seq second) possible))
                     (shared-unknown-problem-origin (mapcat second possible)))
            unchecked-return (if origin (t/with-unknown-source t/unknown origin) t/unknown)]
        (doseq [[at [code message extra]] incomplete]
          (apply report! ctx at code message (mapcat identity extra)))
        (assoc shape :arities
               (mapv (fn [[arity problems]]
                       ;; A rejected fixed branch at the variadic minimum still
                       ;; wins at runtime. The remaining rest arity starts above it.
                       (let [minimum (t/arity-minimum arity)
                             minimum (if (and (:rest arity) (contains? blocked minimum)) (inc minimum) minimum)
                             remaining (max 0 (- minimum (max n (count (:params arity)))))
                             residual (cond-> (-> arity
                                                  (update :params #(vec (drop n %)))
                                                  (dissoc :rest-min :map-edits :composition :captured-args))
                                        (pos? remaining) (assoc :rest-min remaining)
                                        (::env/map-parameters arity)
                                        (update ::env/map-parameters
                                                #(into {} (for [[i sym] % :when (>= i n)] [(- i n) sym]))))
                             deferred? (or (:deferred-call arity)
                                           (and (:composition arity) (or (seq (:params residual)) (next possible))))]
                         (if (seq problems)
                           (assoc (select-keys residual [:params :rest :rest-min :kwargs :keyword-regex?])
                                  :ret unchecked-return)
                           (cond-> residual
                             (or deferred? (::arithmetic-operator arity) (::t/row-widths arity))
                             (assoc :captured-args (into (or (:captured-args arity) []) inputs))
                             (and deferred? (:composition arity)) (assoc :composition (:composition arity))
                             (and (not deferred?) (or (:map-edits arity) (:composition arity)))
                             (assoc :ret (or (specialize-call-return ctx node arity inputs nil) t/unknown))))))
                     possible))))))

(defn- partial-shape [ctx node f args inputs]
  (let [ty (t/resolve-t (:env ctx) (eff ctx (or (first inputs) (infer ctx f))))
        supplied (when inputs (subvec inputs 1))]
    (if (= :all (:t ty))
      (partial-generic ctx node ty args supplied)
      (if-let [shape (or (function-shape ctx (call-shape ty))
                         (composition-entry (composition-projection ctx f ty)))]
        ;; The residual function no longer receives the arguments used to
        ;; specialize a call to the original recursive function.
        (partial-from-shape ctx node (if (::contextual-self-call (meta shape))
                                     (vary-meta shape dissoc ::contextual-self-call)
                                     shape)
                            args supplied)
        (if (return-type-without-arity ty)
          (if (some #{t/never} (or supplied (mapv #(infer ctx %) args))) t/never ty)
          (do (when-not supplied (run! #(infer ctx %) args))
              (check-composable! ctx f ty "partial")
              (when (= :unknown (:t ty)) (located-unknown-result ty))))))))

(defn- partial-function [ctx node f args inputs]
  (let [shape (partial-shape ctx node f args inputs)
        plan (when (and (= :fn (:t shape)) (identical? f (second (:children node))))
               (partial-validation-plan ctx node))]
    (function-result
     (if plan
       (update shape :arities
               #(mapv (fn [arity] (assoc arity :deferred-call {:op :validation :guard-plan plan})) %))
       shape))))

(defn- single-map [ctx ty]
  (let [ms (t/members (:env ctx) ty)]
    (when (and (= 1 (count ms)) (#{:map :map-of} (:t (first ms)))) (first ms))))

(defn- check-key-value!
  "Check a qualified key's Spec. Recover with the declaration after a definite mismatch."
  [ctx k vnode vtype]
  (if-let [{:keys [file pos schema-origins]} (when (qualified-keyword? k) (get-in (:env ctx) [:specs k]))]
    (let [actual (eff ctx vtype) expected (t/ref-t k)
          result (t/sub-result (:env ctx) actual expected)
          emit (fn [problem]
                 (let [[code message details] (annotate-schema-problem ctx expected problem)
                       details (cond-> details
                                 (and file pos (empty? schema-origins))
                                 (update :related (fnil conj []) {:file file :pos pos :message "key contract"}))]
                   (apply report! ctx vnode code message (mapcat identity details))))]
      (case (:status result)
        :inconclusive (emit (incomplete-problem ctx actual expected result))
        :mismatch (emit (or (nested-platform-problem ctx "TSP2322" actual expected result)
                            ["TSP2322" (str (t/show actual) " is not assignable to " (show-ref ctx expected))]))
        :proved nil)
      ;; Other checks recover with the declaration. Explicit s/keys validation
      ;; still observes the value that was actually stored at runtime.
      (if (= :mismatch (:status result))
        (vary-meta expected assoc ::t/recovered-key-value actual)
        vtype))
    vtype))

(defn- written-key-type [ctx k node vtype]
  (let [alternatives (if (= :union (:t vtype)) (:types vtype) [vtype])]
    (cond
      (and (qualified-keyword? k) (get-in ctx [:env :specs k]))
      (dissoc (check-key-value! ctx k node vtype) :fresh)
      ;; Literal writes retain their runtime representation. In particular
      ;; (= 1 1N) does not mean that both values satisfy int?.
      (or (and (= :lit (:t vtype)) (literal-node? node))
          (every? #(and (= :lit (:t %)) (keyword? (:val %))) alternatives))
      (dissoc vtype :fresh)
      :else (widen vtype))))
