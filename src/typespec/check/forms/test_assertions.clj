(in-ns 'typespec.check)

(defn- test-body-context [ctx]
  (-> ctx (dissoc :load-time? :recur-target ::expected-npe)
      (assoc ::test-code true)))

(doseq [head '[clojure.test/deftest clojure.test/deftest- clojure.test/set-test]]
  (defmethod special head [ctx node _]
    (infer-body (test-body-context ctx) (next (args-of node)))
    t/unknown))

(defmethod special 'clojure.test/testing [ctx node _]
  (infer-body (assoc ctx ::test-code true) (args-of node)))

(defn- literal-parser-exception ^Class [parser arg]
  (when (and parser (not= :str (:op arg)) (literal-node? arg))
    (cond
      (not= parser 'clojure.core/parse-uuid) IllegalArgumentException
      (= :nil (:op arg)) NullPointerException
      :else ClassCastException)))

(defn- literal-lookup-data? [node]
  (or (literal-node? node)
      (and (#{:vector :map} (:op node)) (empty? (:directives node))
           (not (env/tag-node node)) (every? literal-lookup-data? (:children node)))))

(defn- literal-lookup-outcome [ctx expr]
  (let [[_ source key fallback :as parts] (:children expr)
        op (proofs/stable-proof-head ctx expr)]
    (when (and (#{'clojure.core/nth 'clojure.core/get 'clojure.core/get-in} op)
               (#{3 4} (count parts)) (every? literal-lookup-data? (rest parts))
               (proofs/stable-collection-callable? ctx op))
      (case op
        clojure.core/get :normal
        clojure.core/get-in
        (when (stable-get-in-indexing? ctx)
          (case (:op key)
            (:vector :nil) :normal
            (:num :kw :bool) IllegalArgumentException
            nil))
        clojure.core/nth
        (cond
          (= :nil (:op key)) NullPointerException
          (not= :num (:op key)) ClassCastException
          (int? (:val key))
          (let [index (checked-int-index (:val key))
                string? (= :str (:op source))
                size (count (if string? (:val source) (:children source)))]
            (cond
              (nil? index) ArithmeticException
              (or (= :nil (:op source)) (and fallback (neg? index))) :normal
              (not (#{:str :vector} (:op source))) UnsupportedOperationException
              (or fallback (< -1 index size)) :normal
              string? StringIndexOutOfBoundsException
              :else IndexOutOfBoundsException)))))))

(defn- assertion-body-context [ctx exception body]
  (let [ctx (try-boundary ctx)
        class-name (when (= :sym (:op exception))
                     (t/resolve-class (get-in ctx [:file :imports]) (:val exception)))
        expr (first body)
        arg (second (:children expr))
        direct-parser (when (and (not (next body)) (literal-node? arg)) (unary-string-parser ctx expr))
        failure (literal-parser-exception direct-parser arg)
        ^Class expected (when (and class-name (not (next body))) (t/load-class class-name))
        lookup (when (and expected (.isAssignableFrom Throwable expected))
                 (literal-lookup-outcome ctx expr))
        npe? (= "java.lang.NullPointerException" class-name)
        invalid? (= "java.lang.IllegalArgumentException" class-name)]
    (when (and direct-parser (= :str (:op arg)) (empty? (:directives arg)) (not (env/tag-node arg))
               expected (.isAssignableFrom Throwable expected))
      (let [refine (get unary-callback-refiners (symbol (name direct-parser)))
            result (refine (t/lit (:val arg)))]
        (report! ctx arg "TSP420-05"
                 (str (name direct-parser) (if (= t/nil-t result) " returns nil" " returns normally")
                      " for this string, so the expected exception is never thrown"))))
    (when (= :normal lookup)
      (report! ctx expr "TSP420-05"
               (str (:val (first (:children expr)))
                    " returns normally for these arguments, so the expected exception is never thrown")))
    (cond-> ctx
      (and (class? lookup) (.isAssignableFrom expected lookup))
      (assoc ::expected-lookup-failure expr)
      npe? (assoc ::expected-npe body)
      (and (not (next body)) (= "java.lang.IndexOutOfBoundsException" class-name))
      (assoc ::expected-bad-group expr)
      (and expected (.isAssignableFrom Throwable expected))
      (assoc ::expected-string-index-throw expr)
      (and expected (.isAssignableFrom expected StringIndexOutOfBoundsException))
      (assoc ::expected-subs-bounds expr)
      (and expected (.isAssignableFrom expected ArithmeticException))
      (assoc ::expected-subs-overflow expr)
      (and (not (next body)) (= "java.lang.IllegalStateException" class-name))
      (assoc ::expected-static-binding expr)
      (and invalid? (not (next body))) (assoc ::expected-bad-replacement expr)
      (and (not (next body)) (#{"java.util.MissingFormatArgumentException" "java.util.IllegalFormatException"} class-name))
      (assoc ::expected-format-arity expr)
      (and (not (next body)) (#{"java.util.IllegalFormatConversionException" "java.util.IllegalFormatException"} class-name))
      (assoc ::expected-format-type expr)
      (and failure expected (.isAssignableFrom expected failure))
      (assoc ::expected-parser-input arg)
      (and failure expected (not (.isAssignableFrom expected failure)))
      (assoc ::parser-input arg
             ::parser-exception (str (name direct-parser) " throws " (.getSimpleName failure)
                                     " for " (parse/unparse arg))))))

(defn- predicate-call-fix [ctx test message]
  ;; Calling the predicate changes runtime behavior. Only offer this as a
  ;; review edit, and preserve comments and whitespace between the symbols.
  (let [{:keys [row col]} (:pos test)
        {:keys [end-row end-col]} (:pos message)]
    (when (and (plain-local ctx message) (not (:synthetic message))
               (empty? (:meta test)) (empty? (:meta message))
               (every? pos-int? [row col end-row end-col])
               (neg? (compare [row col] [end-row end-col])))
      {:fixes [{:risk "review"
                :title (str "Call " (:val test) " on " (:val message))
                :edits [{:range {:start [row col] :end [row col]} :text "("}
                        {:range {:start [end-row end-col] :end [end-row end-col]} :text ")"}]}]})))

(defn- check-bare-predicate! [ctx test message]
  (when (and (= :sym (:op test)) (not (:synthetic test)) (not (:guards-disabled? ctx)))
    (when-let [op (proofs/guard-symbol ctx test)]
      (let [head (symbol (name op))]
        (when (and (= "clojure.core" (namespace op))
                   (or (primitive-predicates head) (builtins/jvm-type-predicates head)
                       (t/collection-interface-predicates head) (guards/exact-number-predicates head)
                       (#{'nil? 'some? 'true? 'false? 'fn? 'ifn? 'seqable? 'counted? 'empty?
                          'pos? 'neg? 'zero? 'odd? 'even? 'uuid? 'inst? 'integer? 'coll?} head))
                   (proofs/stable-collection-callable? ctx op))
          (report! ctx test "TSP8002"
                   (str "assertion always passes because " (:val test) " is a function"
                        (when message ". The second argument is the failure message")
                        ". Call the predicate in the assertion")
                   (or (predicate-call-fix ctx test message) {})))))))

(defn- check-assertion-shape! [ctx test message]
  (if (= :sym (:op test))
    (check-bare-predicate! ctx test message)
    (when (and (= :list (:op test)) (= 2 (count (:children test)))
               (not (:synthetic test)) (not (:guards-disabled? ctx)))
      (let [head (first (:children test))
            op (proofs/guard-symbol ctx head)]
        (when (and (#{'clojure.core/= 'clojure.core/not= 'clojure.core/==
                      'clojure.core/< 'clojure.core/<= 'clojure.core/> 'clojure.core/>=} op)
                   (proofs/stable-collection-callable? ctx op))
          (report! ctx test "TSP8002"
                   (str (:val head) " with one argument always returns " (not= op 'clojure.core/not=)
                        (when message ". The second argument to the assertion is the failure message")
                        ". Put both values inside the comparison")))))))

(defn- check-test-assertion [ctx assertion]
  (let [[operator exception & args] (:children assertion)
        dispatch (:val operator)]
    (if (and (= :list (:op assertion)) (= :sym (:op operator))
             (#{'thrown? 'thrown-with-msg?} dispatch) exception)
      (let [with-message? (= 'thrown-with-msg? dispatch)
            body (if with-message? (next args) args)]
        (when (and with-message? (seq args)) (infer ctx (first args)))
        (infer-body (assertion-body-context ctx exception body) body))
      (when assertion (infer ctx assertion)))))

(defmethod special 'clojure.test/is [ctx node _]
  (let [[assertion & messages] (args-of node)
        ctx (assoc ctx ::test-code true)]
    (when-not (next messages) (check-assertion-shape! ctx assertion (first messages)))
    (check-test-assertion ctx assertion)
    (run! #(infer ctx %) messages)
    ;; is catches assertion failures and execution continues with the next test.
    t/unknown))

(defn- instantiate-test-row [bindings node]
  ;; Like do-template, substitute once and keep the original cell locations.
  (cond
    (= :sym (:op node)) (get bindings (:val node) node)
    (seq (:children node)) (update node :children #(mapv (partial instantiate-test-row bindings) %))
    :else node))

(defmethod special 'clojure.test/are [ctx node _]
  (let [[params template & cells] (args-of node)
        ctx (assoc ctx ::test-code true)
        columns (mapv :val (:children params))
        width (count columns)]
    (cond
      (not (and (= :vector (:op params)) (every? #(= :sym (:op %)) (:children params))))
      (report! ctx (or params node) "TSP420-02" "are expects a vector of symbols")

      (or (nil? template)
          (if (zero? width) (seq cells) (or (empty? cells) (not (zero? (mod (count cells) width))))))
      (report! ctx node "TSP2554" "are expects an assertion and complete rows of examples")

      (pos? width)
      (doseq [row (partition width cells)]
        (cancellation/checkpoint!)
        (check-test-assertion (assoc ctx ::test-row {:template (:pos template)
                                                     :first-cell (:pos (first row))})
                              (instantiate-test-row (zipmap columns row) template))))
    t/unknown))

(defmethod special 'clojure.test/with-test [ctx node _]
  (let [[definition & body] (args-of node)]
    (if definition
      (let [ty (infer ctx definition)]
        (when-not (= t/never ty)
          (infer-body (test-body-context ctx) body))
        ty)
      (do (report! ctx node "TSP2554" "with-test expects a definition")
          t/unknown))))

(defn- function-arities-and-results [env type]
  (apply t/union
         (for [member (t/members env type)]
           (if (= :fn (:t member))
             (update member :arities
                     (fn [arities]
                       (mapv (fn [{:keys [params rest] :as arity}]
                               (cond-> (assoc arity :params (vec (repeat (count params) t/unknown)))
                                 rest (assoc :rest t/unknown)))
                             arities)))
             member))))

(doseq [h '[def defonce]]
  (defmethod special h [ctx node _]
    (when-let [init (env/definition-initializer node)]
      (let [actual (infer ctx init)
            target (second (:children node))]
        (if-let [signature (env/hinted-var-function (:file ctx) target)]
          (check-return! ctx init (function-arities-and-results (:env ctx) actual) signature)
          (if (composition-return-hint? ctx init (env/hint-type (:file ctx) target))
            (let [shape (if (= :all (:t actual)) (:body actual) actual)
                  results (or (seq (keep :ret (:arities shape))) [(or (:ret shape) t/unknown)])]
              (check-hint! ctx target (apply t/union results) "return type of the composition" :return))
            (check-hint! ctx target actual "type of the initializer" :var)))))
    t/unknown))
