(in-ns 'typespec.check)

(defn- large-function-body? [definition]
  (let [{:keys [row end-row]} (:pos definition)]
    (and row end-row (>= (- end-row row) 16))))

(defn- returned-parameter [ctx params arity node]
  (when (and (= :sym (:op node)) (not (env/tag-node node)))
    (when-let [param (plain-local ctx node)]
      (when (= 1 (get (frequencies (env/parameter-bindings params)) param))
        (first
         (keep-indexed (fn [i binding]
                         (when (and (= :sym (:op binding)) (= param (:val binding))
                                    (empty? (:directives binding)) (not (env/tag-node binding))
                                    (= :unknown (get-in arity [:params i :t])))
                           i))
                       (:children params)))))))

(defn- parameter-guard [ctx head test param]
  (let [positive? (= head 'clojure.core/when)
        subject? #(and (= param (plain-local ctx %)) (not (env/tag-node %)))
        op (when (and (= :list (:op test)) (= 2 (count (:children test)))
                      (subject? (second (:children test))))
             (proofs/stable-proof-head ctx test))]
    (cond
      (and (not positive?) (not (proofs/stable-proof-var? (:env ctx) 'clojure.core/not))) nil
      (and positive? (subject? test)) :truthy
      (= op (if positive? 'clojure.core/some? 'clojure.core/nil?)) :identity
      (and (= op (if positive? 'clojure.core/seq 'clojure.core/empty?))
           (proofs/stable-proof-var? (:env ctx) 'clojure.core/seq)) :nonempty
      ;; A checked unary predicate can prove emptiness even if its
      ;; name is project-specific. Trusted and partial summaries do not.
      (and op (not positive?) (stable-empty-test? ctx)
           (let [{:keys [domain mode plan]} (guard-call ctx test)]
             (and (= :checked mode) (= t/unknown domain) (= [:count-equal 0] plan)))) :counted
      :else nil)))

(defn- projection-body [ctx body]
  ;; In (let [v expr] v), expr runs in the original parameter scope
  ;; even if v shadows a parameter. Only simplify for return projections.
  (let [form (first body)]
    (if (and (= 1 (count body)) (= :list (:op form)) (= 3 (count (:children form)))
             (= :vector (:op (second (:children form))))
             (= 'clojure.core/let (proofs/stable-proof-head ctx form)))
      (let [[_ bindings result] (:children form)
            [local init] (:children bindings)]
        (if (and (= 2 (count (:children bindings)))
                 (= :sym (:op local) (:op result)) (simple-symbol? (:val local))
                 (= (:val local) (:val result))
                 (every? #(and (empty? (:directives %)) (not (env/tag-node %)))
                         [bindings local init result]))
          [init]
          body))
      body)))

(defn- mapped-vector-parameter [ctx sym params body arity]
  ;; The outermost function in (comp f ...) produces each result. An
  ;; inner mapper, a nonempty seed or an extra transducer changes that fact.
  (let [form (first body)]
    (when (and (= 1 (count body)) (#{3 4} (count (:children form)))
               (= :vector (:kind (:ret arity))) (= :unknown (:t (:of (:ret arity)))))
      (let [op (proofs/stable-proof-head ctx form)
            [seed xf :as args] (args-of form)
            mapper (case op
                     clojure.core/mapv (when (= 2 (count args)) seed)
                     clojure.core/into (when (and (= 3 (count args)) (= :vector (:op seed))
                                                 (empty? (:children seed)) (not (env/tag-node seed))
                                                 (= 'clojure.core/mapcat (proofs/stable-proof-head ctx xf))
                                                 (= 1 (count (args-of xf))))
                                         (first (args-of xf)))
                     nil)]
        (when (and mapper (plain-conditional-return? form))
          (let [composed? (= 'clojure.core/comp (proofs/stable-proof-head ctx mapper))
                callback (if composed? (first (args-of mapper)) mapper)]
            (when-some [i (returned-parameter ctx params arity callback)]
              {:op :parameter-result :guard :mapped-vector :operator sym :index i
               :consumer op :composed? composed? :fallback (:ret arity)})))))))

(defn- mapped-sum-parameter [ctx sym params body arity]
  ;; A three-argument transduce calls (+) to obtain the initial zero.
  ;; Unseeded reduce can return its first element without calling +.
  (let [form (first body)]
    (when (and (= 1 (count body)) (#{4 5} (count (:children form))))
      (let [op (proofs/stable-proof-head ctx form)
            transduce? (= 'clojure.core/transduce op)
            args (args-of form)]
        (when (or transduce? (and (= 'clojure.core/reduce op) (= 3 (count args))))
          (let [[xf reducer seed source]
                (if transduce?
                  (if (= 4 (count args)) args [(first args) (second args) nil (peek args)])
                  (let [[reducer seed mapped] args]
                    [mapped reducer seed (second (args-of mapped))]))
                mapper (first (args-of xf))
                composed? (= 'clojure.core/comp (proofs/stable-proof-head ctx mapper))
                callback (if composed? (first (args-of mapper)) mapper)]
            (when (and (= 'clojure.core/map (proofs/stable-proof-head ctx xf))
                       (= (if transduce? 1 2) (count (args-of xf)))
                       (= 'clojure.core/+ (proofs/guard-symbol ctx reducer))
                       (or (nil? seed) (and (= :num (:op seed)) (int? (:val seed)) (not (env/tag-node seed))))
                       (plain-conditional-return? form))
              (when-some [i (returned-parameter ctx params arity callback)]
                {:op :parameter-result :guard :mapped-sum :operator sym :index i
                 :consumer op :source-index (returned-parameter ctx params arity source)
                 :composed? composed? :fallback (:ret arity)}))))))))

(defn- parameter-result [ctx sym params body arity]
  ;; A direct read of a unique, unhinted fixed parameter returns the
  ;; caller's value. Destructuring or a primitive hint can change it.
  (let [form (first body)]
    (when (and (= 1 (count body))
               (or (= :sym (:op form))
                   (and (= :list (:op form)) (= 3 (count (:children form)))
                        (= :sym (:op (peek (:children form))))))
               (proofs/stable-proof-var? (:env ctx) sym))
      (let [descriptor {:op :parameter-result :operator sym :fallback (:ret arity)}]
        (if-let [i (returned-parameter ctx params arity form)]
          (assoc descriptor :index i :guard :identity)
          (when (and (= :list (:op form))
                     (some #(= :unknown (:t %)) (t/members (:env ctx) (:ret arity))))
            (let [[_ test value] (:children form)
                  head (proofs/stable-proof-head ctx form)]
              (when (and (#{'clojure.core/when 'clojure.core/when-not} head)
                         (plain-conditional-return? form))
                (when-let [i (returned-parameter ctx params arity value)]
                  (when-let [guard (parameter-guard ctx head test (:val value))]
                    (assoc descriptor :index i :guard guard)))))))))))

(defn- flat-map-parameter [pattern local]
  (let [pairs (partition 2 (:children pattern))
        defaults (env/attr-get pattern :or)
        default-pairs (partition 2 (:children defaults))
        default (some (fn [[k v]] (when (= local (:val k)) v)) default-pairs)]
    ;; Only the common, flat subset of legacy and alpha destructuring.
    ;; Computed selectors and defaults can refer to other bindings.
    (when (and (or (nil? defaults)
                   (and (= :map (:op defaults))
                        (every? (fn [[k v]] (and (= :sym (:op k)) (literal-node? v))) default-pairs)))
               (every? (fn [[k v]]
                         (cond
                           (= :sym (:op k)) (and (simple-symbol? (:val k)) (literal-node? v))
                           (= :as (:val k)) (= :sym (:op v))
                           (= :or (:val k)) true
                           :else (when-let [directive (keys-directive k)]
                                   (and (not (:bang? directive)) (= :vector (:op v))
                                        (every? #(and (= :sym (:op %)) (simple-symbol? (:val %))
                                                      (not= '& (:val %))) (:children v))))))
                       pairs))
      (when-let [selector (some (fn [[k v]]
                                 (cond
                                   (= local (:val k)) (literal-type (:val v))
                                   (some #(= local (:val %)) (:children v))
                                   (when-let [key-of (:key-of (keys-directive k))]
                                     (literal-type (key-of local)))))
                               pairs)]
        {:guard :map-binding :selector selector :default (literal-type (:val default))}))))

(defn- flat-vector-parameter [pattern local]
  (let [items (:children pattern)]
    (when (every? #(and (= :sym (:op %)) (not= '& (:val %))) items)
      (when-let [i (first (keep-indexed #(when (= local (:val %2)) %1) items))]
        {:guard :vector-binding :position i}))))

(defn- returned-binding [ctx sym params body arity]
  (let [form (first body)]
    (when (and (= 1 (count body)) (= :sym (:op form)) (not (env/tag-node form))
               (some #(#{:map :vector} (:op %)) (:children params))
               (proofs/stable-proof-var? (:env ctx) sym)
               (some #(= :unknown (:t %)) (t/members (:env ctx) (:ret arity))))
      (when-let [local (plain-local ctx form)]
        (when (= 1 (get (frequencies (env/parameter-bindings params)) local))
          (first
           (keep-indexed
            (fn [index pattern]
              (when (and (#{:map :vector} (:op pattern))
                         (not (:declared-parameter-type pattern))
                         (not (source-contains? #(or (seq (:directives %)) (env/tag-node %)) pattern)))
                (when-let [binding (case (:op pattern)
                                     :map (flat-map-parameter pattern local)
                                     :vector (flat-vector-parameter pattern local))]
                  (assoc binding :op :parameter-result :operator sym :index index :fallback (:ret arity)))))
            (:children params))))))))

(defn- parameter-literal [ctx sym params body arity]
  (let [form (first body)
        result (:ret arity)
        children (:children form)
        field (case (:op form)
                :map (when (and (= :map (:t result)) (= (* 2 (count (:req result))) (count children))) :req)
                :vector (when (and (= :vector (:kind result)) (= (count (:items result)) (count children))) :items)
                nil)]
    (when (and field (= 1 (count body)) (<= 1 (count (field result)) 8)
               (empty? (:directives form)) (not (env/tag-node form))
               (proofs/stable-proof-var? (:env ctx) sym))
      (loop [remaining (if (= field :items) (map-indexed vector children) (partition 2 children))
             slots []]
        (if-let [[k value] (first remaining)]
          ;; Qualified keys can impose a spec and recover with its type.
          (let [key (if (= field :items) k
                        (when (literal-node? k) (map-literal-key k)))]
            (when (and (some? key) (not (qualified-keyword? key)) (contains? (field result) key))
              (if (literal-node? value)
                (recur (next remaining) slots)
                (when-let [i (returned-parameter ctx params arity value)]
                  (recur (next remaining) (conj slots [key i]))))))
          (when (seq slots)
            {:op :parameter-result :guard :literal :operator sym :field field
             :slots slots :arity (count (:params arity)) :fallback result}))))))

(defn- parameter-operand [ctx params arity node]
  (if (literal-node? node)
    (literal-type (:val node))
    (returned-parameter ctx params arity node)))

(defn- parameter-path [ctx params arity form positions?]
  ;; Only capture steps rooted in a plain parameter. Keys and defaults
  ;; remain simple operands, so paths cannot contain further lookups.
  (when (= :list (:op form))
    (let [operand #(parameter-operand ctx params arity %)
          [_ source & keys] (:children form)
          threaded? (and (<= 1 (count keys) 8)
                         (every? #(and (= :kw (:op %)) (literal-node? %)) keys)
                         (= 'clojure.core/-> (proofs/stable-proof-head ctx form)))]
      (loop [node (if threaded? source form)
             steps (if threaded? (map #(vector :keyword (:val %) t/nil-t) keys) ())]
        (if-let [index (returned-parameter ctx params arity node)]
          {:index index :steps (vec steps)}
          (when (and (< (count steps) 8) (= :list (:op node))
                     (empty? (:directives node)) (not (env/tag-node node)))
            (let [[head source key default] (:children node)
                  n (count (:children node))
                  op (proofs/stable-proof-head ctx node)
                  step (cond
                         (and positions? (= 2 n)
                              (#{'clojure.core/first 'clojure.core/second 'clojure.core/last 'clojure.core/peek} op)
                              (proofs/stable-collection-callable? ctx op))
                         [:position op]

                         (and positions? (= 'clojure.core/nth op) (<= 3 n 4)
                              (proofs/stable-collection-callable? ctx op))
                         (cond-> [:nth (operand key)] default (conj (operand default)))

                         (and (= :kw (:op head)) (literal-node? head) (<= 2 n 3))
                         [:keyword (:val head) (if key (operand key) t/nil-t)]

                         (and (= 'clojure.core/get op) (<= 3 n 4))
                         [:get (operand key) (if default (operand default) t/nil-t)]

                         (and (= 'clojure.core/get-in op) (<= 3 n 4)
                              (= :vector (:op key)) (empty? (:directives key))
                              (not (env/tag-node key)) (<= 1 (count (:children key)) 8))
                         (let [path (mapv operand (:children key))]
                           (when (every? some? path)
                             [:get-in path (if default (operand default) t/nil-t)])))]
              (when (and step (every? some? step))
                (recur source (conj steps step))))))))))

(defn- parameter-read [ctx params arity form]
  (parameter-path ctx params arity form false))

(defn- parameter-source [ctx params arity node]
  (or (returned-parameter ctx params arity node)
      (parameter-read ctx params arity node)))

(defn- parameter-test [ctx params arity test]
  (if-let [source (parameter-source ctx params arity test)]
    {:subject source}
    (when (and (= :list (:op test)) (= 2 (count (:children test))))
      (let [head (proofs/stable-proof-head ctx test)]
        (when-let [plan (guards/unary-type-test head)]
          (when (proofs/stable-collection-callable? ctx head)
            (when-let [source (parameter-source ctx params arity (second (:children test)))]
              {:subject source :plan plan})))))))

(defn- parameter-binding-test [ctx params arity head bindings]
  (let [[binding init] (:children bindings)
        some? (#{'clojure.core/if-some 'clojure.core/when-some} head)]
    (when (and (= :vector (:op bindings)) (= 2 (count (:children bindings)))
               (empty? (:directives bindings)) (not (env/tag-node bindings))
               (= :sym (:op binding)) (simple-symbol? (:val binding))
               (empty? (:directives binding)) (not (env/tag-node binding))
               (or (not some?) (proofs/stable-proof-var? (:env ctx) 'clojure.core/nil?)))
      (when-let [subject (parameter-source ctx params arity init)]
        (cond-> {:subject subject :local (:val binding)}
          some? (assoc :plan [:nil false]))))))

(defn- threaded-call [step first? acc]
  (if (= :list (:op step))
    (let [[h & args] (:children step)]
      (assoc step :children (vec (if first? (concat [h acc] args) (concat [h] args [acc])))))
    {:op :list :pos (:pos step) :children [step acc]}))

(defn- parameter-choice [ctx sym params body arity]
  ;; Store only literal types, argument indices and paths. An omitted else
  ;; returns nil, including when if-not reverses the two branches.
  (let [form (first body)]
    (when (and (= 1 (count body)) (= :list (:op form)) (<= 3 (count (:children form)) 9)
               (proofs/stable-proof-var? (:env ctx) sym))
      (let [head (proofs/stable-proof-head ctx form)
            inverted? (#{'clojure.core/if-not 'clojure.core/when-not} head)
            operand #(or (parameter-operand ctx params arity %) (parameter-read ctx params arity %))]
        (cond
          (and (#{'clojure.core/cond-> 'clojure.core/cond->>} head)
               (= 4 (count (:children form))))
          ;; A single conditional step either reads a field or returns
          ;; the original argument. Subsequent steps can change the accumulator.
          (let [[_ input test step] (:children form)]
            (when-let [index (returned-parameter ctx params arity input)]
              (when-let [condition (parameter-test ctx params arity test)]
                (let [call (threaded-call step (= 'clojure.core/cond-> head) input)]
                  (when-let [read (parameter-read ctx params arity call)]
                    (assoc condition :op :parameter-result :guard :choice :operator sym
                           :positive read :negative index
                           :arity (count (:params arity)) :fallback (:ret arity)))))))

          (#{'clojure.core/and 'clojure.core/or} head)
          (let [operands (mapv operand (args-of form))]
            (when (every? some? operands)
              {:op :parameter-result :guard :logical :operator sym
               :and? (= 'clojure.core/and head) :operands operands
               :arity (count (:params arity)) :fallback (:ret arity)}))

          (<= (count (:children form)) 4)
          (let [[_ test then else] (:children form)
                condition (cond
                            (or (= 'clojure.core/if head)
                                (and (= 'clojure.core/if-not head) (proofs/stable-proof-var? (:env ctx) 'clojure.core/not))
                                (and (not else) (#{'clojure.core/when 'clojure.core/when-not} head)))
                            (parameter-test ctx params arity test)

                            (or (#{'clojure.core/if-let 'clojure.core/if-some} head)
                                (and (not else) (#{'clojure.core/when-let 'clojure.core/when-some} head)))
                            (parameter-binding-test ctx params arity head test))]
            (when condition
              ;; A local may shadow a parameter or even get. Don't resolve
              ;; lookups in that scope using the outer environment.
              (let [yes (cond
                          (not (:local condition)) (operand then)
                          (and (= :sym (:op then)) (= (:local condition) (:val then)))
                          (when (and (empty? (:directives then)) (not (env/tag-node then))) :bound)
                          :else (parameter-operand ctx params arity then))
                    no (if else (operand else) t/nil-t)]
                (when (and yes no)
                  (assoc (dissoc condition :local) :op :parameter-result :guard :choice :operator sym
                         :positive (if inverted? no yes) :negative (if inverted? yes no)
                         :arity (count (:params arity)) :fallback (:ret arity)))))))))))

(defn- parameter-lookup [ctx sym params body arity]
  ;; Retain only a bounded list of lookups, never syntax or a lexical
  ;; context. Integer operands refer to argument slots, literals are types.
  (let [form (first body)]
    (when (and (= 1 (count body)) (= :list (:op form))
               (#{:unknown :union} (:t (:ret arity)))
               (some #(= :unknown (:t %)) (t/members (:env ctx) (:ret arity)))
               (proofs/stable-proof-var? (:env ctx) sym))
      (when-let [read (parameter-path ctx params arity form true)]
        (assoc read :op :parameter-result :guard :lookup :operator sym
               :arity (count (:params arity)) :fallback (:ret arity))))))

(defn- literal-case-capture [ctx sym params body]
  (let [form (peek body)]
    (when (and (= :list (:op form)) (= 'case (proofs/builtin-head ctx form))
               (= 1 (count body)) (empty? (:directives form)) (not (env/tag-node form))
               (proofs/stable-proof-var? (:env ctx) sym)
               (proofs/stable-proof-var? (:env ctx) 'clojure.core/case))
      (let [[test & clauses] (args-of form)
            param (:val test)
            index (first (keep-indexed #(when (and (= :sym (:op %2)) (= param (:val %2))) %1)
                                       (:children params)))]
        (when (and index (= :sym (:op test)) (empty? (:directives test)) (not (env/tag-node test))
                   (= 1 (get (frequencies (env/parameter-bindings params)) param))
                   (<= 2 (count clauses) 65) (plain-conditional-return? form))
          {:form form :index index :results (volatile! {}) :default (volatile! nil)
           :has-default? (odd? (count clauses))})))))

(defn- delegated-return [ctx sym bodies arities index]
  ;; Follow only a plain tail call to another fixed arity of the same
  ;; definition. Use results already inferred for all inputs. A cycle
  ;; or a parameter hint requiring a call-site proof ends the search.
  (loop [i index remaining (count arities)]
    (let [{:keys [params body]} (nth bodies i)
          call (peek body)
          head (first (:children call))]
      (when (and (pos? remaining) (= :list (:op call)) (= :sym (:op head))
                 (empty? (:directives call)) (empty? (:directives head))
                 (not (env/tag-node call)) (not (env/tag-node head))
                 (every? #(and (= :sym (:op %)) (not= (:val head) (:val %))) (:children params))
                 (= sym (proofs/guard-symbol ctx head)))
        (let [argc (dec (count (:children call)))
              [j & others] (keep-indexed #(when (t/arity-fits? %2 argc) %1) arities)
              {:keys [params ret inferred rest kwargs]} (get arities j)]
          (when (and j (not= i j) (empty? others) inferred (not rest) (not kwargs)
                     (every? #(= :unknown (:t %)) params))
            (case (:t ret)
              :unknown (recur j (dec remaining))
              (:any :never) nil
              ret)))))))

(defn- resolve-arity-delegates [ctx sym bodies arities]
  (reduce-kv (fn [result i {:keys [inferred ret]}]
               (if (and inferred (= :unknown (:t ret)))
                 (if-let [resolved (delegated-return ctx sym bodies arities i)]
                   (assoc-in result [i :ret] resolved)
                   result)
                 result))
             arities arities))

(defn- recursive-return-origins [sym file bodies provisional]
  ;; Only a read during inference sees this provisional signature. A solved
  ;; arity (including one with an explicit unknown contract) keeps its source.
  (update provisional :arities
          #(mapv (fn [{:keys [ret] :as arity} body]
                   (let [pos (get-in body [:params :pos])]
                     (if (and pos (= :unknown (:t ret)) (not (t/unknown-source ret))
                              (not (t/unknown-origins ret)))
                       (assoc arity :ret (t/with-unknown-source ret {:reason :recursive-return
                                                                   :file file :pos pos :symbol (str sym)}))
                       arity)))
                 % bodies)))

(defn- locate-inferred-return [ret ctx sym params]
  ;; The caller knows which arity returned the value even if several
  ;; branches could have produced it. Never guess a branch or replace
  ;; a more specific origin discovered in the body.
  (if (and ctx (= :unknown (:t ret)) (not (t/unknown-source ret))
           (not (t/assumption ret)) (:pos params) (get-in ctx [:file :file])
           (proofs/stable-proof-var? (:env ctx) sym))
    (t/with-unknown-source ret {:reason :unresolved-inferred-return
                                :file (get-in ctx [:file :file]) :pos (:pos params) :symbol (str sym)})
    ret))

(defn- function-type-plan [env sym v]
    (let [arities (get-in v [:type :arities])
          bodies (get-in v [:parts :arities])
          stable? (and (= 1 (get (:root-definitions env) sym))
                       (not (dynamic-definition? v)))
          never-return? (fn [{:keys [ret]}]
                          (and (seq bodies) (never-type? env ret)))
          declares-never? (some never-return? arities)
          fallback (if declares-never?
                     (update (:type v) :arities
                             (fn [arities]
                               (mapv #(cond-> % (never-return? %) (assoc :ret (t/unknown-from :unproved-never)))
                                     arities)))
                     (:type v))
          verify-never? (and declares-never? stable? (not (:generated-declaration? (:definition v))))
          missing-return? (some #(= :unknown (:t (:ret %))) arities)
          spec-bodies (when (or verify-never? (and missing-return? (= :fdef (:source v)) stable?))
                        (spec-inference-bodies v arities))
          infer-return? (and missing-return? (not (:generated-declaration? (:definition v)))
                             (or (= :hints (:source v)) (some some? spec-bodies)))
          java-return-hint? (fn [{:keys [ret]}] (and (= :class (:t ret)) (:platform ret)))
          stable-source-return? (and stable? (= :hints (:source v))
                                     (not (:generated-declaration? (:definition v))))
          inspect-string-tail? (and stable-source-return? (some unchecked-char-sequence? arities)
                                    (proofs/stable-proof-var? env sym)
                                    (some #(string-result-tail? env (:pfile v) (peek (:body %)) 5) bodies))
          java-result-hint? (fn [{:keys [ret] :as arity}]
                              (and stable-source-return? (java-return-hint? arity)
                                   (or (array-component ret)
                                       (#{"java.security.cert.CertificateFactory" "java.util.regex.Pattern"} (:name ret))
                                       (java/generic-class? (:name ret))
                                       (when-let [^Class cls (t/load-class (:name ret))]
                                         (.isAssignableFrom Throwable cls)))))
          reify-tails (when (and stable-source-return? (some java-return-hint? arities)
                                 (proofs/stable-proof-var? env sym))
                        (mapv #(reify-return-tail env (:pfile v) %) bodies))
          inspect-java-tail? (and (:strict-nil env) stable-source-return?
                                  (proofs/stable-proof-var? env sym)
                                  (some java-return-hint? arities)
                                  (some #(java-tail-form? (:pfile v) (:body %)) bodies))
          shape-candidate? (and (#{:hints :sig :fdef} (:source v))
                                stable?
                                (= 1 (count arities) (count bodies))
                                (not (get-in v [:type :arities 0 :rest]))
                                (not (get-in v [:type :arities 0 :kwargs]))
                                (= 1 (count (get-in v [:type :arities 0 :params]))))]
      (cond
        (and (not stable?) (#{:hints :sig} (:source v)) (get-in env [:var-declarations sym :conditional-function?]))
        t/unknown
        (not (or infer-return? verify-never? shape-candidate? inspect-string-tail?
                 (some some? reify-tails) inspect-java-tail? (some java-result-hint? arities))) fallback
        :else
        (let [entry (volatile! nil)
              pending (when (large-function-body? (:definition v)) (AtomicReference.))
              compute (fn [ctx]
            (let [env (:env ctx)
                  fctx (function-context ctx v)
                  ars (mapv (fn [a fallback-arity {:keys [params body]} reify-tail]
                              (let [hinted? (or (java-result-hint? a)
                                                (and inspect-java-tail? (java-return-hint? a)
                                                     (java-tail-form? (:pfile v) body)))
                                    inferred? (and infer-return? (= :unknown (:t (:ret a))))
                                    verify? (and verify-never? (never-return? a))
                                    string-tail? (and inspect-string-tail? (unchecked-char-sequence? a)
                                                      (string-result-tail? env (:pfile v) (peek body) 5))]
                                (cond
                                  (and reify-tail (java-return-hint? a))
                                  (retain-reify-return-interfaces fctx fallback-arity reify-tail)
                                  (or (nil? params) (not (or verify? shape-candidate? inferred? hinted? string-tail?)))
                                  fallback-arity
                                  :else
                                  (let [{:keys [fixed rest]} (env/split-params params)
                                        origin-ctx (when (and inferred? (= :hints (:source v)) (not coverage/*state*))
                                                     (assoc fctx ::infer-return-provenance true))
                                        c (reduce (fn [c [p ty]]
                                                    (let [body-type (env/parameter-body-type ty)]
                                                      (bind-pattern c p (if origin-ctx
                                                                          (untyped-parameter origin-ctx p body-type)
                                                                          body-type))))
                                                  fctx (map vector fixed (:params a)))
                                        c (if rest
                                            (let [tail (cond-> a
                                                         (and origin-ctx (:rest a))
                                                         (update :rest #(untyped-rest-element origin-ctx rest %)))]
                                              (bind-pattern c rest (or (when (or spec-bodies (:rest a))
                                                                         (arity-body-tail c (count fixed) tail))
                                                                      (:kwargs a) t/unknown)))
                                            c)
                                        capture (when (and inferred? stable? (= :hints (:source v)) (not rest))
                                                  (literal-case-capture c sym params body))
                                        c (cond-> c capture (assoc ::tail-case capture))
                                        a (if (or inferred? hinted? verify? string-tail?)
                                            (let [{:keys [forms tests]} (env/function-conditions params body)
                                                  facts (when tests
                                                          (let [file (assoc (:pfile v) :locals (set (keys (:locals fctx))))]
                                                            (seq (env/pre-facts (:env ctx) file params body))))
                                                  ret (binding [*types* nil *trust* (atom {:cast 0 :any 0 :ignore 0}) *ignores* (atom [])]
                                                        (infer-body (apply-body-preconditions c facts tests) forms))]
                                              (cond
                                                verify? (if (= :never (:t ret)) (assoc a :ret t/never) fallback-arity)
                                                string-tail? (if (and (not (t/assumption ret))
                                                                      (= :proved (:status (t/contract-sub-result env ret (t/prim :string)))))
                                                               (assoc a ::string-result (with-meta (t/prim :string) (meta (:ret a))))
                                                               fallback-arity)
                                                inferred? (let [result (inferred-return-type c (last forms) ret)]
                                                            (assoc a :ret (locate-inferred-return result (when stable? origin-ctx) sym params)
                                                                   :inferred true))
                                                :else (assoc a :ret (with-java-return-facts env ret (:ret a)))))
                                            fallback-arity)
                                        param (first fixed)
                                        expr (first body)
                                        edits (when (and shape-candidate? (not rest) (= :sym (:op param)) (= 1 (count body))
                                                         (not (source-contains? :directives expr)))
                                                (seq (infer-map-edits c (:val param) expr)))
                                        projection (when (and inferred? stable? (= :hints (:source v)) (not rest))
                                                     (let [body (projection-body c body)]
                                                       (or (parameter-result c sym params body a)
                                                           (parameter-choice c sym params body a)
                                                           (returned-binding c sym params body a)
                                                           (parameter-lookup c sym params body a)
                                                           (parameter-literal c sym params body a)
                                                           (mapped-vector-parameter c sym params body a)
                                                           (mapped-sum-parameter c sym params body a))))
                                        guarded-result
                                        (when (and shape-candidate? (= :hints (:source v))
                                                   (= :sym (:op param)) (= 1 (count body))
                                                   (= :unknown (:t (first (:params a)))))
                                          (cond
                                            inferred?
                                            (when-not (get-in env [:var-declarations sym :root-may-change?])
                                              (inferred-conditional-return c (:val param) expr))
                                            (and (:strict-nil env) (:platform (:ret a)) (proofs/stable-proof-var? env sym))
                                            (hinted-conditional-return c (:val param) expr (:ret a))))]
                                    (cond-> a
                                      edits (assoc :map-edits (vec edits))
                                      projection (assoc :deferred-call projection)
                                      (and capture (seq @(:results capture)))
                                      (assoc :deferred-call {:op :literal-case :index (:index capture)
                                                             :has-default? (:has-default? capture)
                                                             :results @(:results capture) :default @(:default capture)
                                                             :fallback (:ret a)})
                                      guarded-result (assoc :deferred-call (assoc guarded-result :fallback (:ret a))))))))
                            arities (:arities fallback) (or spec-bodies bodies) (or reify-tails (repeat nil)))
                  ars (if (and stable? (= :hints (:source v)) (< 1 (count ars))
                               (= (count ars) (count bodies)) (proofs/stable-proof-var? env sym))
                        (resolve-arity-delegates fctx sym bodies ars)
                        ars)
                  ty (assoc (:type v) :arities ars)]
              ty))]
          (fn [ctx]
            (let [result (inferred-var-result sym fallback #(memoized-return entry ctx compute pending))]
              (if (and (identical? result fallback) infer-return? (= :hints (:source v))
                       (= (count arities) (count bodies)) (not coverage/*state*))
                (recursive-return-origins sym (get-in v [:pfile :file]) bodies result)
                result)))))))

(defn- closed-return? [v]
  ;; These bodies can read only literals and their own unhinted parameters.
  ;; There is no other Var, predicate proof, destructuring or lexical capture.
  (and (= :hints (:source v)) (empty? (:bindings v))
       (seq (get-in v [:parts :arities]))
       (every? (fn [{:keys [params body]}]
                 (let [names (mapv :val (:children params))]
                   (and (= :vector (:op params)) (literal-node? params)
                        (every? #(and (= :sym (:op %)) (literal-node? %)
                                      (simple-symbol? (:val %)) (not= '& (:val %)))
                                (:children params))
                        (= 1 (count body))
                        (let [node (first body)]
                          (and (literal-node? node)
                               (or (#{:num :str :kw :bool :nil :char} (:op node))
                                   (and (= :sym (:op node)) (some #{(:val node)} names))))))))
               (get-in v [:parts :arities]))))

(defn- shared-function-plan [declarations opts sym v]
  (let [plan (function-type-plan declarations sym v)]
    (if (and (::parallel-bodies opts) (fn? plan) (closed-return? v))
      (binding [*rets* (atom {}) *return-events* nil *types* nil *diags* (atom [])
                *trust* (atom {:cast 0 :any 0 :ignore 0}) *ignores* (atom [])]
        (plan {:env declarations :opts opts}))
      plan)))

(defn- function-plans [declarations opts]
  ;; Most checks use a single nil mode. Share the table across workers
  ;; and build it only when that mode first resolves a declared Var.
  (delay
    (into {} (map (fn [[sym v]]
                    [sym (delay (shared-function-plan declarations opts sym v))]))
          (:vars declarations))))

(defn- composition-return-hint? [ctx node type]
  ;; Multi-stage comp always creates a function. A final, non-callable
  ;; class tag on its Var describes invocation results, even without :arglists.
  (and (= :class (:t type)) (= :list (:op node)) (<= 3 (count (:children node)))
       (empty? (:directives node)) (not (env/tag-node node))
       (not (:guards-disabled? ctx))
       (= 'clojure.core/comp (proofs/guard-symbol ctx (first (:children node))))
       (proofs/stable-collection-callable? ctx 'clojure.core/comp)
       (when-let [^Class c (t/load-class (:name type))]
         (and (java.lang.reflect.Modifier/isFinal (.getModifiers c))
              (not (.isAssignableFrom clojure.lang.IFn c))))))

(defn- hinted-composition [ctx sym {:keys [type java-initializer]}]
  (let [{:keys [file node]} java-initializer]
    (when (and (composition-return-hint? (assoc ctx :file file :locals {}) node type)
               (env/stable-var-initializer (:env ctx) sym))
      (let [actual (initializer-type ctx sym java-initializer)]
        (if (#{:fn :all} (:t actual))
          actual
          ^{::t/fn-instance true} {:t :fn :arities [] :ret type})))))

(defn var-type
  "Resolve a declared signature or infer its return in the caller's checking context."
  [ctx sym]
  (if-let [v (get (:vars (:env ctx)) sym)]
    (let [plan (if-let [plans (::function-type-plans (:env ctx))]
                 (force (get (force (get plans (:strict-nil (:env ctx)))) sym))
                 (function-type-plan (:env ctx) sym v))]
      (if (fn? plan) (plan ctx) plan))
    (if-let [{:keys [file node]} (get (:atom-initializers (:env ctx)) sym)]
      (inferred-var-result sym t/unknown
                           #(quietly {:env (:env ctx) :file file :opts (:opts ctx)
                                      :locals {} :load-time? true} node))
      (let [{:keys [constant hint hinted-function literal-root collection-initializer
                    conversion-initializer regex-initializer combinator-initializer memfn-initializer]}
            (env/unique-var-initializer (:env ctx) sym)
            rewritten? (:root-may-change? (get (:var-declarations (:env ctx)) sym))]
        (or (:type constant)
            (when (and (:node constant) (or (:literal? constant) (not rewritten?)))
              (initializer-type ctx sym constant))
            hinted-function
            (when (:java-initializer hint) (hinted-composition ctx sym hint))
            (when (and collection-initializer (java-collection-hint? (:type hint))
                       (not (:guards-disabled? ctx)) (env/stable-var-initializer (:env ctx) sym))
              (with-java-return-facts (:env ctx) (initializer-type ctx sym collection-initializer) (:type hint)))
            (when (and regex-initializer (not rewritten?) (not (:guards-disabled? ctx)))
              (when-let [type (regex-initializer-type ctx sym regex-initializer)]
                (if-let [expected (:type hint)] (with-java-return-facts (:env ctx) type expected) type)))
            (proven-java-root-type ctx sym hint)
            (when (and (= :lit (:t literal-root)) (:platform (:type hint)) (:strict-nil (:opts ctx))
                       (not (:guards-disabled? ctx)) (env/stable-var-initializer (:env ctx) sym)
                       (t/sub? (:env ctx) literal-root (dissoc (:type hint) :platform)))
              (dissoc (:type hint) :platform))
            (:type hint)
            (when (and (not rewritten?) (not (:guards-disabled? ctx)))
              (or literal-root
                  (when (and collection-initializer (env/stable-var-initializer (:env ctx) sym))
                    (initializer-type ctx sym collection-initializer))
                  (when (and memfn-initializer (env/stable-var-initializer (:env ctx) sym)
                             (proofs/stable-collection-callable? ctx 'clojure.core/memfn)
                             (= 'memfn (proofs/builtin-head (assoc ctx :file (:file memfn-initializer) :locals {})
                                                     (:node memfn-initializer))))
                    (initializer-type ctx sym memfn-initializer))
                  (when (and combinator-initializer (env/stable-var-initializer (:env ctx) sym))
                    (combinator-root-type ctx sym combinator-initializer))
                  (when conversion-initializer (initializer-type ctx sym conversion-initializer)))))))))
