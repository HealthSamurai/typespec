(in-ns 'typespec.check)

(defn- inline-partial-arguments [ctx node captured args]
  ;; Recover positions only when the entire capture is visible at this call.
  ;; No syntax nodes need to escape into a function type or a return cache.
  (loop [target (first (:children node)), remaining (count captured), sites args]
    (cond
      (zero? remaining) sites
      (and (= :list (:op target)) (= 'partial (proofs/builtin-head ctx target))
           (proofs/stable-collection-callable? ctx 'clojure.core/partial))
      (let [[f & prefix] (args-of target)]
        (if (<= 1 (count prefix) remaining)
          (recur f (- remaining (count prefix)) (into (vec prefix) sites))
          args))
      :else args)))

(defn- specialize-call-return [ctx node arity arg-types arg-nodes]
  (let [inputs (if-let [captured (:captured-args arity)]
                 (into captured arg-types)
                 arg-types)
        steps (:composition arity)]
    (cond
      (and (::reify-result arity) (not (:guards-disabled? ctx)) (not (::opaque-root-redefs? ctx)))
      (::reify-result arity)
      (and (::string-result arity) (not (:guards-disabled? ctx))) (::string-result arity)
      (:deferred-call arity)
      (let [sites (if (and (:captured-args arity) (some? arg-nodes))
                    (inline-partial-arguments ctx node (:captured-args arity) arg-nodes)
                    arg-nodes)
            result (run-deferred-call ctx node (:deferred-call arity) inputs sites)]
        (if steps (run-composition ctx node steps result) result))
      (:record-fields arity)
      (let [inferred (specialize-record-return ctx node arity inputs)
            result (if (= t/unknown (:ret arity)) inferred (:ret arity))]
        (if steps (run-composition ctx node steps result) result))
      steps (let [[input default] inputs]
              (run-composition ctx node steps input default))
      (::arithmetic-operator arity)
      (let [operator (::arithmetic-operator arity)]
        (or (cond
              (= 'clojure.core/abs operator) (fixed-abs-result ctx inputs)
              (= 'clojure.core// operator)
              (or (exact-division-result ctx node inputs) (floating-arithmetic-result ctx operator inputs (:ret arity)))
              (#{'clojure.core/num 'clojure.core/rationalize 'clojure.core/numerator 'clojure.core/denominator} operator)
              (rational-result ctx node operator inputs)
              (builtins/fixed-division-operators operator) (fixed-division-result ctx node operator inputs)
              (builtins/fixed-extremum-operators operator) (fixed-extremum-result ctx operator inputs)
              (builtins/fixed-order-operators operator) (fixed-order-result ctx operator inputs)
              (builtins/fixed-bitwise-operators operator) (fixed-bitwise-result ctx operator inputs)
              (#{'clojure.core/bigint 'clojure.core/biginteger} operator)
              (big-integer-cast-result ctx node operator inputs)
              (#{'clojure.core/char 'clojure.core/unchecked-char} operator)
              (checked-cast-result ctx node operator inputs (first arg-nodes))
              (builtins/integral-cast-bounds operator)
              (or (checked-cast-result ctx node operator inputs (first arg-nodes))
                  (integral-cast-result ctx operator inputs))
              (builtins/unchecked-fixed-operators operator) (unchecked-fixed-result ctx operator inputs)
              (builtins/unchecked-int-operators operator) (unchecked-int-result ctx node operator inputs)
              (#{'clojure.core/float 'clojure.core/double 'clojure.core/unchecked-float 'clojure.core/unchecked-double} operator)
              (or (when (= 'clojure.core/float operator)
                    (checked-cast-result ctx node operator inputs (first arg-nodes)))
                  (floating-cast-result ctx operator inputs (:ret arity)))
              (builtins/unchecked-casts operator) (unchecked-cast-result ctx operator inputs (:ret arity))
              (builtins/arithmetic-operators operator) (arithmetic-result ctx node operator inputs (:ret arity)))
            (:ret arity)))
      :else (specialize-map-return ctx node arity (first arg-types)))))

(defn- spec-inference-bodies [entry arities]
  (let [bodies (into {} (map (fn [{:keys [params] :as body}]
                               (let [{:keys [fixed rest]} (env/split-params params)]
                                 [[(count fixed) (boolean rest)] body])))
                     (get-in entry [:parts :arities]))
        fixed (keep (fn [[n variadic?]] (when-not variadic? n)) (keys bodies))
        [variadic-prefix variadic-body] (some (fn [[[n variadic?] body]] (when variadic? [n body])) bodies)
        keyword-params? (= :map (-> variadic-body :params env/split-params :rest :op))]
    (mapv (fn [{:keys [params rest kwargs keyword-regex?] :as arity}]
            (let [n (count params)]
              (cond
                kwargs (when (and keyword-regex? keyword-params? (= n variadic-prefix) (empty? fixed))
                         variadic-body)
                rest (when (and (= n variadic-prefix) (not-any? #(t/arity-fits? arity %) fixed))
                       variadic-body)
                :else (or (get bodies [n false]) (when (and variadic-prefix (<= variadic-prefix n)) variadic-body)))))
          arities)))

(defn- arity-body-tail [ctx prefix {:keys [params rest rest-min kwargs]}]
  (cond
    kwargs (if (some #(empty? (:req %)) (map-members ctx kwargs)) (t/union kwargs t/nil-t) kwargs)
    rest
    (let [minimum (or rest-min 0)
          tail {:t :coll :kind :seq :of rest :min-count (max 1 minimum)}]
      (if (zero? minimum) (t/union t/nil-t tail) tail))
    (= prefix (count params)) t/nil-t
    :else (assoc (t/tuple (subvec params prefix)) :kind :seq)))

(defn- compute-var-result [sym provisional compute]
  (when *rets* (swap! *rets* assoc sym provisional))
  (let [result (compute)]
    (when *rets* (swap! *rets* assoc sym result))
    result))

(defn- observed-inference-state []
  [(when-let [sink *diags*] @sink)
   (when-let [sink *types*] @sink)
   (when-let [sink *trust*] @sink)
   (when-let [sink *ignores*] @sink)
   (when-let [sink *case-observations*] @sink)])

(defn- same-inference-state? [[diagnostics types trust ignores cases]]
  (and (identical? diagnostics (when-let [sink *diags*] @sink))
       (identical? types (when-let [sink *types*] @sink))
       (identical? trust (when-let [sink *trust*] @sink))
       (identical? ignores (when-let [sink *ignores*] @sink))
       (identical? cases (when-let [sink *case-observations*] @sink))))

(defn- inferred-var-result [sym provisional compute]
  (if-let [result (get (some-> *rets* deref) sym)]
    (do (when (and *return-events* (not (identical? result (get *batch-returns* sym))))
          (.add ^java.util.ArrayList *return-events* [:read sym result]))
        result)
    (if *return-events*
      (let [nested (java.util.ArrayList.)
            before (observed-inference-state)
            result (binding [*return-events* nested] (compute-var-result sym provisional compute))
            quiet? (same-inference-state? before)]
        (.add ^java.util.ArrayList *return-events* [:infer sym result provisional nested quiet?])
        result)
      (compute-var-result sym provisional compute))))

(defn- regex-initializer-type [ctx sym {:keys [file node]}]
  (let [literal? (= :regex (:op node))
        init-ctx {:env (:env ctx) :file file :opts (:opts ctx) :locals {} :load-time? true}
        head (proofs/builtin-head init-ctx node)
        source-head (:val (first (:children node)))]
    (when (or literal? (= 're-pattern head)
              (and (symbol? source-head) (= "compile" (name source-head))
                   (= "java.util.regex.Pattern" (java-static? init-ctx source-head))))
      (inferred-var-result sym t/unknown
                           #(if literal? (regex-literal-type node) (quietly init-ctx node))))))

(defn- initializer-type [ctx sym {:keys [file node literal?]}]
  (inferred-var-result
   sym t/unknown
   (fn []
     (let [context {:env (:env ctx) :file file :opts (:opts ctx)
                    :locals {} :preserve-literals? true :load-time? true}
           type (dissoc (quietly context node) :fresh)]
       (cond-> type literal? (vary-meta assoc ::known-map-fields true))))))

(defn- stable-combinator? [ctx {:keys [file node operator nested]}]
  (let [context {:env (:env ctx) :file file :locals {} :opts (:opts ctx)}
        [head callback & args] (:children node)
        stable-stage? (fn [stage]
                        (or (= :kw (:op stage))
                            (let [target (proofs/guard-symbol context stage)]
                              (and (= "clojure.core" (some-> target namespace))
                                   (proofs/stable-collection-callable? ctx target)))))]
    (and (= operator (proofs/guard-symbol context head))
         (proofs/stable-collection-callable? ctx operator)
         (proofs/stable-collection-callable? ctx 'clojure.core/apply)
         (or (stable-stage? callback)
             (and (= 'clojure.core/partial operator) (partial-validation-plan context node))
             (and (= 'clojure.core/memoize operator)
                  (or (and nested (stable-combinator? ctx nested))
                      (inline-callback? context callback)
                      (when-let [target (proofs/guard-symbol context callback)]
                        (and (get-in ctx [:env :vars target])
                             (proofs/stable-proof-var? (:env ctx) target))))))
         (case operator
           clojure.core/memoize true
           clojure.core/complement (proofs/stable-collection-callable? ctx 'clojure.core/not)
           (clojure.core/every-pred clojure.core/some-fn)
           (and (every? stable-stage? args)
                (or (< (count args) 3) (proofs/stable-collection-callable? ctx 'clojure.core/list*)))
           clojure.core/comp (and (every? stable-stage? args)
                                  (or (nil? (next args)) (proofs/stable-collection-callable? ctx 'clojure.core/list*)))
           clojure.core/partial (or (<= (count args) 3) (proofs/stable-collection-callable? ctx 'clojure.core/concat))
           clojure.core/fnil (every? #(or (not= :sym (:op %))
                                          (#{"java.lang.Long" "java.lang.Integer" "java.lang.Byte" "java.lang.Short"}
                                           (java-static? context (:val %)))) args)))))

(defn- combinator-root-type [ctx sym initializer]
  (when (stable-combinator? ctx initializer)
    (initializer-type ctx sym initializer)))

(defn- function-context [ctx {:keys [pfile bindings]}]
  (let [fctx {:env (:env ctx) :file pfile :opts (:opts ctx) :locals {} :quiet true}]
    (if (seq bindings)
      (binding [t/*cur-ns* (:ns pfile)
                *types* nil *trust* (atom {:cast 0 :any 0 :ignore 0}) *ignores* (atom [])]
        (-> (reduce bind-pairs (assoc fctx :load-time? true :pending-callbacks (volatile! [])) bindings)
            (dissoc :load-time? :pending-callbacks ::binding-stop)))
      fctx)))

(declare ^:private reversed-type)

(defn- source-contains? [pred node]
  ;; Search in source order without building a lazy tree per function.
  (cond
    (pred node) true
    (empty? (:children node)) false
    :else
    (let [pending (ArrayDeque.)]
      (parse/push-source-nodes! pending (:children node))
      (loop []
        (if-let [child (.poll pending)]
          (if (pred child)
            true
            (do (when-let [children (:children child)]
                  (parse/push-source-nodes! pending children))
                (recur)))
          false)))))

(defn- plain-conditional-return? [expr]
  (not (source-contains? #(or (:directives %) (= 'recur (:val %))) expr)))

(defn- guard-truthy-return [ctx param expr]
  (let [[subject & body] (args-of expr)]
    (when (and (seq body) (= param (plain-local ctx subject))
               (not (env/tag-node subject)) (plain-conditional-return? expr))
      (when-let [matched (first (narrow ctx subject))]
        (let [actual (probe matched #(infer-body % body))]
          (when-not (or (#{:any :unknown} (:t actual)) (t/assumption actual))
            {:op :truthy-return
             :positive (inferred-return-type matched (last body) actual)
             :negative t/nil-t}))))))

(defn- guard-instance-return [ctx param expr]
  (let [[test & body] (args-of expr)
        [clazz subject & extra] (args-of test)]
    (when (and (seq body) (empty? extra) (= 'instance? (proofs/builtin-head ctx test))
               (= param (plain-local ctx subject))
               (not (get-in ctx [:env :var-declarations 'clojure.core/instance? :root-may-change?]))
               (plain-conditional-return? expr))
      (when-let [^Class clazz (some-> (class-symbol-name ctx clazz) t/load-class)]
        (when-let [matched (first (refine-path ctx subject #(class-instance-parts ctx clazz subject %)))]
          (let [actual (probe matched #(infer-body % body))]
            (when-not (or (#{:any :unknown} (:t actual)) (t/assumption actual))
              {:op :instance-return :class-name (.getName clazz)
               :positive (inferred-return-type matched (last body) actual) :negative t/nil-t})))))))

(defn- guard-nil-return [ctx param expr]
  (let [[test absent & alternatives] (args-of expr)
        [operator subject & extra] (:children test)]
    (when (and (= :list (:op test)) (empty? extra)
               (= 'clojure.core/nil? (proofs/guard-symbol ctx operator))
               (empty? (:directives operator)) (not (env/tag-node operator))
               (empty? (:directives test)) (not (env/tag-node test))
               (= param (plain-local ctx subject)) (not (env/tag-node subject))
               (= :nil (:op absent)) (literal-node? absent)
               (seq alternatives) (even? (count alternatives))
               (plain-conditional-return? expr))
      (when-let [present (first (some-contexts ctx subject))]
        (let [remaining (assoc expr :children (into [(first (:children expr))] alternatives))
              actual (quietly present remaining)]
          (when-not (or (#{:any :unknown} (:t actual)) (t/assumption actual))
            ;; All non-nil Clojure values are instances of Object.
            {:op :instance-return :class-name "java.lang.Object"
             :positive (inferred-return-type present remaining actual) :negative t/nil-t}))))))

(defn- forwarded-conditional-return [ctx param expr]
  (let [head (first (:children expr))
        sym (:val head)
        [argument & extra] (args-of expr)]
    (when (and (= :list (:op expr)) (= :sym (:op head)) (= param (plain-local ctx argument))
               (empty? extra) (empty? (:directives head)) (empty? (:directives expr))
               (not (or (env/tag-node head) (env/tag-node expr) (contains? (:locals ctx) sym))))
      (let [{:keys [type sym]} (read-var ctx sym head :call)
            [arity & others] (:arities type)
            summary (:deferred-call arity)]
        (when (and (empty? others) (#{:instance-return :truthy-return} (:op summary))
                   (not (or (:captured-args arity) (:composition arity)
                            (:root-may-change? (get (:var-declarations (:env ctx)) sym)))))
          summary)))))

(defn- inferred-conditional-return [ctx param expr]
  (case (proofs/builtin-head ctx expr)
    cond (guard-nil-return ctx param expr)
    when (or (guard-truthy-return ctx param expr)
             (guard-instance-return ctx param expr))
    reverse
    (let [[source & extra] (args-of expr)]
      (when (and (empty? extra) (not (get-in ctx [:env :var-declarations 'clojure.core/reverse :root-may-change?])))
        (when-let [summary (forwarded-conditional-return ctx param source)]
          (when (every? #(#{:coll :nil :never} (:t %))
                        (mapcat #(t/members (:env ctx) %) ((juxt :positive :negative) summary)))
            (let [reverse-type #(if (= t/never %) t/never (reversed-type ctx %))]
              (-> summary (update :positive reverse-type) (update :negative reverse-type)))))))
    (forwarded-conditional-return ctx param expr)))

(defn- hinted-conditional-return [ctx param expr hint]
  (when (and (= 'clojure.core/when (proofs/stable-proof-head ctx expr))
             (not= :extern (get-in ctx [:env :vars 'clojure.core/when :source])))
    (when-let [summary (guard-truthy-return ctx param expr)]
      (let [env (assoc (:env ctx) :strict-nil true)
            hint (dissoc hint :platform)]
        (when (t/sub? env (:positive summary) hint)
          (assoc summary :hinted? true))))))

(defn- java-collection-hint? [hint]
  (and (= :class (:t hint))
       (#{"java.lang.Iterable" "java.util.Collection" "java.util.List" "java.util.Set" "java.util.Map"}
        (:name hint))))

(defn- with-java-return-facts [env observed hint]
  (let [present (t/remove-nil env observed)]
    (cond
      (compatible-array-hint? env (t/members env present) hint)
      (hinted-value-type env observed hint)

      (and (:strict-nil env) (::java-non-null (meta observed)) (not (t/assumption observed))
           (t/sub? env observed (dissoc hint :platform)))
      (hinted-value-type env observed hint)

      (and (java-collection-hint? hint)
           (every? #(#{:coll :map :map-of} (:t %)) (t/members env present))
           (t/sub? env present hint)) observed

      (and (or (:java-element-class present) (:java-map-classes present) (:java-known-args present)
               (:java-generic-receiver present) (:java-element-upper-bound present) (:java-x509-factory? present)
               (:java-argument-bounds present)
               (:java-list-elements present) (:java-map-covariant-slots present) (:java-class-target present)
               (some? (:java-class-array? present))
               (:java-empty-collection? present) (:java-random-access-list? present) (:java-optional present)
               (:java-map-content present) (:java-entry-items present) (:java-element-value present) (:java-exception present)
               (some? (:regex-groups present))
               (:java-write-non-null-args present) (:java-write-argument-types present))
           (t/sub? env present hint))
      (hinted-value-type env observed hint)

      :else hint)))

(defn- proven-java-root-type [ctx sym {:keys [type java-initializer]}]
  (when (and java-initializer (not (:guards-disabled? ctx))
             (or (:strict-nil (:opts ctx)) (str/starts-with? (:name type) "["))
             (env/stable-var-initializer (:env ctx) sym))
    (let [env (:env ctx)
          observed (initializer-type ctx sym java-initializer)]
      (when (and (not (:platform observed)) (not (t/assumption observed))
                 (or (::java-non-null (meta observed))
                     (and (array-component observed)
                          (or (:exact-array? observed) (:array-length observed) (length/constrained? observed))))
                 (t/sub? env observed (dissoc type :platform)))
        (hinted-value-type env observed type)))))

(defn- java-tail-form? [file body]
  (loop [node (peek body), depth 0]
    (when (and (< depth 4) (= :list (:op node)))
      (let [operator (:val (first (:children node)))
            core (t/core-name file operator)]
        (cond
          (#{'let 'do} core) (recur (peek (:children node)) (inc depth))
          (#{'. '.. 'new} core) true
          (symbol? operator) (str/starts-with? (name operator) ".")
          :else false)))))

(declare ^:private reify-result-type)

(defn- reify-return-tail [env file {:keys [params body]}]
  (loop [node (peek body), file (update file :locals (fnil into #{}) (env/parameter-bindings params)), remaining 4]
    (when (and (pos? remaining) (= :list (:op node))
               (empty? (:directives node)) (not (env/tag-node node)))
      (let [[head bindings] (:children node)
            core (t/core-name file (:val head))]
        (when (and (#{'let 'do 'reify} core) (empty? (:directives head)) (not (env/tag-node head)))
          (let [sym (symbol "clojure.core" (name core))]
            (when (and (proofs/stable-proof-var? env sym) (not= :extern (get-in env [:vars sym :source])))
              (case core
                reify node
                do (recur (peek (:children node)) file (dec remaining))
                let (when (and (= :vector (:op bindings)) (even? (count (:children bindings))))
                      (let [patterns (take-nth 2 (:children bindings))]
                        (recur (peek (:children node))
                               (update file :locals (fnil into #{}) (mapcat env/parameter-bindings patterns))
                               (dec remaining))))))))))))

(defn- retain-reify-return-interfaces [ctx arity node]
  (let [hint (:ret arity)
        type (reify-result-type ctx node)
        hinted-class (:name hint)
        directly-implemented (cons (:name type) (:interfaces type))]
    (if (and (= :class (:t type)) (some #{hinted-class} directly-implemented))
      (assoc arity ::reify-result
             (assoc type :name hinted-class :exact-reify? true
                    :interfaces (into [] (remove #{hinted-class}) directly-implemented)))
      arity)))

(defn- unchecked-char-sequence? [{:keys [ret]}]
  (and (= :class (:t ret))
       (= "java.lang.CharSequence" (:name ret))
       (::t/unchecked-contract (meta ret))))

(defn- string-result-tail? [env file node depth]
  (when (and node (pos? depth) (empty? (:directives node)) (not (env/tag-node node)))
    (case (:op node)
      :str true
      :list (let [[operator _ yes no & extra] (:children node)
                  core (t/core-name file (:val operator))]
              (when (and core (proofs/stable-proof-var? env (symbol "clojure.core" (name core))))
                (case core
                  (str format) true
                  (let do) (string-result-tail? env file (peek (:children node)) (dec depth))
                  (if if-not if-let if-some)
                  (and (empty? extra)
                       (string-result-tail? env file yes (dec depth))
                       (string-result-tail? env file no (dec depth)))
                  false)))
      false)))

(defn- same-return? [x y]
  ;; Type evidence also lives in metadata. Preserve collection iteration order
  ;; and representation when substituting one worker's result for another's.
  (or (identical? x y)
      (and (identical? (class x) (class y))
           (same-return? (meta x) (meta y))
           (if (coll? x)
             (and (= (count x) (count y))
                  (loop [left (seq x) right (seq y)]
                    (if left
                      (and (same-return? (first left) (first right))
                           (recur (next left) (next right)))
                      true)))
             (and (some? x) (.equals ^Object x y))))))

(defn- replay-return-events [returns events]
  (reduce
   (fn [values [op sym result provisional nested quiet?]]
     (case op
       :fork (if (replay-return-events values sym) values (reduced nil))
       :read (if (same-return? (get values sym) result) values (reduced nil))
       :infer
       (if-let [prior (get values sym)]
         ;; Serial inference would skip this whole subtree, including its writes.
         (if (and quiet? (same-return? prior result)) values (reduced nil))
         (if-let [next-values (replay-return-events (assoc values sym provisional) nested)]
           (assoc next-values sym result)
           (reduced nil)))))
   returns events))

(defn- return-counters []
  (into {:empty-entries (ConcurrentHashMap/newKeySet)}
        (map (fn [k] [k (LongAdder.)]))
        (concat [:reused :from-guard :waits :wait-nanos :return-bypass :return-empty-repeat]
                timings/return-misses timings/return-outcomes)))

(defn- memoized-return-entry [entry ctx compute mode]
  (let [env (:env ctx)
        saved @entry
        miss (cond
               (nil? saved) :return-miss-empty
               (not= mode (:mode saved)) :return-miss-mode
               (not (t/same-display-context? (:display-namespaces saved) (:ns saved) t/*cur-ns*))
               :return-miss-display
               (not (every? (fn [[k proof]] (identical? (guards/summary env k) proof)) (:proofs saved)))
               :return-miss-guards)
        returns (when-not miss (replay-return-events @*rets* (:events saved)))]
    (when *return-stats*
      ;; Each function owns one volatile. Count repeated empty reads even
      ;; when different workers race to compute the same entry.
      (when (and (= miss :return-miss-empty)
                 (not (.add ^java.util.Set (:empty-entries *return-stats*) entry)))
        (.increment ^LongAdder (:return-empty-repeat *return-stats*)))
      (let [counter (cond (not returns) (or miss :return-miss-replay)
                          (and (not *guard-validation*) (:guard-validation saved)) :from-guard
                          :else :reused)]
        (.increment ^LongAdder (get *return-stats* counter))))
    (if returns
      (do (reset! *rets* returns)
          (when *return-events* (.addAll ^java.util.ArrayList *return-events* (:events saved)))
          (when (and t/*display-namespaces* (seq (:display-namespaces saved)))
            (vswap! t/*display-namespaces* into (:display-namespaces saved)))
          (:result saved))
      (let [events (java.util.ArrayList.)
            proofs (volatile! {})
            display-namespaces (volatile! #{})
            definition? (volatile! false)
            before (observed-inference-state)
            result (binding [*return-events* events *batch-returns* nil
                             guards/*proof-reads* proofs t/*display-namespaces* display-namespaces
                             *nested-definition* definition?]
                     (timings/measured :return-inference (compute ctx)))]
        (when *return-events* (.addAll ^java.util.ArrayList *return-events* events))
        ;; The enclosing cache entry must validate observations made by
        ;; nested inferences as well as observations made by its own body.
        (when (and guards/*proof-reads* (seq @proofs))
          (vswap! guards/*proof-reads* merge @proofs))
        (when (and t/*display-namespaces* (seq @display-namespaces))
          (vswap! t/*display-namespaces* into @display-namespaces))
        (when (and *nested-definition* @definition?)
          (vreset! *nested-definition* true))
        (let [outcome (cond @definition? :return-skip-definition
                            (same-inference-state? before) :return-stored
                            :else :return-skip-observations)]
          (when *return-stats* (.increment ^LongAdder (get *return-stats* outcome)))
          (when (= outcome :return-stored)
            (vreset! entry {:mode mode :display-namespaces @display-namespaces :ns t/*cur-ns*
                            :proofs @proofs :events events :result result :guard-validation *guard-validation*})))
        result))))

(defn- memoized-return
  ([entry ctx compute] (memoized-return entry ctx compute nil))
  ([entry ctx compute pending]
   ;; Other caller state is discarded by function-context. Reuse still
   ;; depends on the observed returns, predicate proofs and display scope.
   (if (or (not (::parallel-bodies (:opts ctx))) *types* *case-observations*
           *var-uses* coverage/*state* t/*inconclusive*
           (and *nested-definition* @*nested-definition*))
     (do (when *return-stats* (.increment ^LongAdder (:return-bypass *return-stats*)))
         (timings/measured :return-inference (compute ctx)))
     (let [opts (:opts ctx)
           mode [(boolean (:strict opts)) (::strict-scope opts) (::transitive-strict opts)
                 *ordered-reduction* t/*strict-shapes*]]
       (if (and pending *return-waits* (nil? @entry))
         (return-waits/coalesce! *return-waits* *return-stats* pending entry (:env ctx) mode
                                 #(memoized-return-entry entry ctx compute mode))
         (memoized-return-entry entry ctx compute mode))))))
