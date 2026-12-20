(in-ns 'typespec.check)

(defn- fresh-let-java-argument [ctx bindings body]
  (let [[binding init] (take-last 2 (:children bindings))
        sym (:val binding)
        type (get (:locals ctx) sym)]
    (when (and (= 1 (count body)) (= :sym (:op binding))
               (empty-java-collection? ctx init type))
      (when-let [{:keys [args]} (direct-java-construction ctx (first body))]
        (let [local? #(and (= :sym (:op %)) (= sym (:val %)))
              argument (first (filter local? args))]
          ;; The collection reaches the constructor without a previous use or escaping through another argument.
          (when (and argument
                     (= 1 (count (take 2 (filter local? (mapcat #(tree-seq :children :children %) args))))))
            argument))))))

;; Each call returns a fresh array filled with reflection descriptors.
(def ^:private reflection-array-members
  '{getConstructors "[Ljava.lang.reflect.Constructor;"
    getDeclaredConstructors "[Ljava.lang.reflect.Constructor;"
    getMethods "[Ljava.lang.reflect.Method;"
    getDeclaredMethods "[Ljava.lang.reflect.Method;"})

(defn- reflection-array-initializer [node]
  (when (and (= :list (:op node)) (empty? (:directives node)) (not (env/tag-node node)))
    (let [[head receiver member & extra] (:children node)
          op (:val head)
          method (cond
                   (and (= '. op) (empty? extra) (= :sym (:op member))) (:val member)
                   (and (= :sym (:op head)) (nil? member) (simple-symbol? op)
                        (str/starts-with? (name op) "."))
                   (symbol (subs (name op) 1)))]
      (when-let [array-name (reflection-array-members method)]
        (when (and receiver (empty? (:directives head)) (not (env/tag-node head)))
          {:receiver receiver :array-name array-name})))))

(def ^:private array-read-operators
  '{clojure.core/count 1 clojure.core/alength 1 clojure.core/aget 2})

(def ^:private array-read-names (into #{} (map (comp symbol name)) (keys array-read-operators)))

(def ^:private array-reader-safe-macros
  '#{clojure.core/let clojure.core/loop clojure.core/fn clojure.core/case clojure.core/cond
     clojure.core/when clojure.core/when-not clojure.core/if-not clojure.core/if-let clojure.core/when-let
     clojure.core/and clojure.core/or})

(defn- accessor-can-change? [ctx names safe-macros node]
  (case (:op node)
    (:vector :map)
    (or (some names (env/parameter-bindings node))
        (some (fn [item] (and (= :list (:op item))
                              (names (:val (first (:children item))))))
              (:children node)))
    :list
    (let [[head _ binding] (:children node)
          op (:val head)]
      (when (symbol? op)
        (or (case (name op)
              "catch" (names (:val binding))
              ("fn" "fn*") (names (:val (second (:children node))))
              ("with-redefs" "with-redefs-fn") true
              false)
            (when-let [target (proofs/guard-symbol ctx head)]
              (and (not (safe-macros target))
                   (or (core/stdlib-macro? target)
                       (contains? (:macros (:env ctx)) target)
                       (contains? (:macro-contracts (:env ctx)) target)))))))
    false))

(defn- read-only-array-uses? [ctx sym remaining body]
  (let [roots (concat (mapcat identity remaining) body)
        nodes (take 257 (mapcat #(tree-seq (comp seq :children) :children %) roots))
        local? #(and (= :sym (:op %)) (= sym (:val %)))]
    (when (and (< (count nodes) 257)
               (not-any? #(some array-read-names (env/parameter-bindings (first %))) remaining)
               (not-any? #(accessor-can-change? ctx array-read-names array-reader-safe-macros %) nodes))
      (let [uses (map :pos (filter local? nodes))
            reads (into []
                        (keep (fn [node]
                                (when (= :list (:op node))
                                  (let [[operator input & _] (:children node)]
                                    (when (and (local? input) (empty? (:directives input))
                                               (not (env/tag-node input)) (empty? (:directives node)))
                                      (let [head (proofs/guard-symbol ctx operator)]
                                        (when (and (= (count (args-of node)) (array-read-operators head))
                                                   (proofs/stable-collection-callable? ctx head))
                                          (:pos input))))))))
                        nodes)]
        ;; Every occurrence must be the array argument of a stable reader.
        (and (seq uses) (every? some? uses) (= (frequencies uses) (frequencies reads)))))))

(defn- read-only-reflection-bindings [ctx bindings body]
  (when-not (:guards-disabled? ctx)
    (let [pairs (partition 2 (:children bindings))]
      (into {}
            (keep (fn [remaining]
                    (let [[pattern init] (first remaining)]
                      (when (and (= :sym (:op pattern)) (:pos pattern) (not (:synthetic pattern))
                                 (empty? (:directives pattern)) (not (env/tag-node pattern)))
                        (when-let [info (reflection-array-initializer init)]
                          (when (read-only-array-uses? ctx (:val pattern) (next remaining) body)
                            [(:pos pattern) info]))))))
            (take-while seq (iterate next (seq pairs)))))))

(def ^:private builder-accessors '#{vswap! conj! assoc! deref})
(def ^:private builder-safe-macros (conj array-reader-safe-macros 'clojure.core/vswap!))

(defn- builder-operator [ctx node]
  (when (and (empty? (:directives node)) (not (env/tag-node node)))
    (when-let [op (proofs/guard-symbol ctx node)]
      ;; A renamed local spelling would need a separate shadowing check.
      (when (and (or (= op (:val node)) (builder-accessors (:val node)))
                 (proofs/stable-collection-callable? ctx op))
        op))))

(defn- local-builder-use [ctx local? node]
  (when (and (= :list (:op node)) (empty? (:directives node)))
    (let [[head cell updater & args] (:children node)]
      (when (and (local? cell) (empty? (:directives cell)) (not (env/tag-node cell))
                 (case (builder-operator ctx head)
                   clojure.core/deref (nil? updater)
                   clojure.core/vswap!
                   (and (proofs/stable-collection-callable? ctx 'clojure.core/vreset!)
                        (case (builder-operator ctx updater)
                          clojure.core/conj! (= 1 (count args))
                          clojure.core/assoc! (= 2 (count args))
                          false))
                   false))
        (:pos cell)))))

(defn- local-builder-init [ctx bindings body]
  ;; Only the last binding can be analyzed against the body alone. Require
  ;; every occurrence to be a direct read or a kind-preserving update.
  (let [parts (:children bindings)
        init (when (vector? parts) (peek parts))]
    (when (and (<= 2 (count parts)) (= :list (:op init))
               (#{'volatile! 'clojure.core/volatile!} (:val (first (:children init))))
               (not (:guards-disabled? ctx))
               (= 'clojure.core/volatile! (proofs/guard-symbol ctx (first (:children init))))
               (proofs/stable-collection-callable? ctx 'clojure.core/volatile!))
      (let [pattern (nth parts (- (count parts) 2))
            sym (:val pattern)
            local? #(and (= :sym (:op %)) (= sym (:val %)))
            nodes (take 257 (mapcat #(tree-seq (comp seq :children) :children %) body))]
        (when (and (= :sym (:op pattern)) (not (:synthetic pattern)) (empty? (:directives pattern))
                   (not (env/tag-node pattern)) (empty? (:directives init)) (not (env/tag-node init))
                   (not-any? #(some builder-accessors (env/parameter-bindings %)) (take-nth 2 parts))
                   (< (count nodes) 257)
                   (not-any? #(accessor-can-change? ctx builder-accessors builder-safe-macros %) nodes))
          (let [uses (map :pos (filter local? nodes))]
            (when (and (seq uses) (every? some? uses)
                       (= (frequencies uses) (frequencies (keep #(local-builder-use ctx local? %) nodes))))
              init)))))))

(defn- lazy-test-probe [ctx bound bindings body]
  ;; A test may use a flag to detect accidental realization of a lazy tail.
  (when (and (::test-code ctx) (= 2 (count (:children bindings))) (= 2 (count body)))
    (let [[flag init] (:children bindings)
          [exercise verify] body
          assertion (first (args-of verify))
          read-flag (first (args-of assertion))]
      (when (and (= :sym (:op flag))
                 (= 'atom (proofs/builtin-head ctx init)) (= [false] (mapv :val (args-of init)))
                 (= 'clojure.test/is (proofs/builtin-head bound exercise))
                 (= 'clojure.test/is (proofs/builtin-head bound verify))
                 (= 'false? (proofs/builtin-head bound assertion)) (= 1 (count (args-of assertion)))
                 (= 'deref (proofs/builtin-head bound read-flag))
                 (= [(:val flag)] (mapv :val (args-of read-flag))))
        (get-in bound [:binding-ids (:val flag)])))))

(defn- check-binding-pairs! [ctx node bindings]
  (when-not (:quiet ctx)
    (cond
      (not= :vector (:op bindings))
      (report! ctx (or bindings node) "TSP113-01" "expected a vector of bindings and initializers")
      (odd? (count (:children bindings)))
      (report! ctx (last (:children bindings)) "TSP113-01" "binding is missing its initializer"))))

(declare ^:private fresh-regex-pattern)

(defn- fresh-match-test [ctx bindings branch]
  ;; Only the final initializer and the first test are adjacent. A later
  ;; binding or another statement could change the matcher's pattern.
  (let [test (second (:children branch))]
    (when (and (#{'.find '.matches '.lookingAt} (get-in test [:children 0 :val]))
               (#{'clojure.core/if 'clojure.core/when 'clojure.core/cond}
                (proofs/stable-proof-head ctx branch)))
      (let [[local init] (take-last 2 (:children bindings))
            receiver (second (:children test))]
        (when (and (= :sym (:op local)) (= (:val local) (plain-local ctx receiver)))
          (when-let [groups (:regex-required-groups (fresh-regex-pattern ctx init))]
            [test groups]))))))

(defmethod special 'let [ctx node _]
  (let [expected (::callback-result ctx)
        ctx (dissoc ctx ::callback-result)
        [bindings & body] (args-of node)
        _ (check-binding-pairs! ctx node bindings)
        pending (volatile! [])
        transducers (volatile! [])
        reflection-bindings (not-empty (read-only-reflection-bindings ctx bindings body))
        read-only-arrays (when reflection-bindings (volatile! #{}))
        observe-array (when reflection-bindings
                        (fn [context pattern init actual]
                          (when-let [{:keys [receiver array-name]} (get reflection-bindings (:pos pattern))]
                            (let [env (:env context)]
                              (when (and (= (:val (first (:children init))) (proofs/builtin-head context init))
                                         (= array-name (:name (t/remove-nil env actual)))
                                         (= "java.lang.Class" (:name (t/remove-nil env (quietly context receiver)))))
                                (vswap! read-only-arrays conj (:val pattern)))))))
        builder (local-builder-init ctx bindings body)
        c (bind-pairs (cond-> (assoc (dissoc ctx ::binding-stop) :pending-callbacks pending
                                    :pending-transducers transducers)
                        builder (assoc ::local-builder-init builder)) bindings observe-array)
        probe (lazy-test-probe ctx c bindings body)
        fresh-argument (fresh-let-java-argument c bindings body)
        match-test (fresh-match-test c bindings (first body))
        analysis (cond-> (dissoc c :pending-callbacks :pending-transducers ::local-builder-init)
                   match-test (assoc ::fresh-match-test match-test)
                   probe (assoc ::lazy-probe probe)
                   fresh-argument (assoc ::fresh-java-argument fresh-argument)
                   (and read-only-arrays (seq @read-only-arrays))
                   (update ::read-only-reflection-arrays (fnil into #{})
                           (map #(get-in c [:binding-ids %]) @read-only-arrays)))
        result (infer-bound-body analysis body expected)]
    (doseq [{:keys [ctx node used?]} (rseq @transducers) :when (not @used?)]
      (transducer-construction ctx node))
    ;; Later bindings may provide context for earlier callbacks.
    (finish-callbacks! ctx (rseq @pending))
    result))

(defmethod special 'letfn [ctx node _]
  (let [expected (::callback-result ctx)
        ctx (dissoc ctx ::callback-result)
        [bindings & body] (args-of node)
        scope (volatile! nil)
        callbacks (into []
                        (keep (fn [definition]
                                (let [[name & declarations] (:children definition)]
                                  (when (and (= :list (:op definition)) (= :sym (:op name)))
                                    (let [head {:op :sym :val 'clojure.core/fn :synthetic true}
                                          init (assoc definition :children (into [head name] declarations))
                                          callback (assoc (local-callback nil init)
                                                          :group-scope scope :active? (volatile! false))]
                                      [name callback])))))
                        (:children bindings))
        analysis (reduce (fn [c [name callback]]
                           (bind c (:val name) (callback-local-type callback) :declaration name))
                         ctx callbacks)]
    (vreset! scope (dissoc analysis :pending-callbacks))
    (let [result (infer-body analysis body expected)]
      (finish-callbacks! ctx (map second (rseq callbacks)))
      result)))

(defn- compiler-instance-method-class [ctx node]
  (when (and (= :list (:op node)) (empty? (:directives node)) (not (env/tag-node node)))
    (let [[head receiver & args] (:children node)
          member (:val head)
          local (plain-local ctx receiver)]
      (when (and local (empty? args) (= :sym (:op head)) (simple-symbol? member)
                 (not (contains? (:locals ctx) member))
                 (str/starts-with? (name member) ".") (> (count (name member)) 1)
                 (not (str/starts-with? (name member) ".-"))
                 (or (compiler-knows? ctx receiver) (contains? (::compiler-receiver-hints ctx) local)))
        (when-let [^Class owner (t/load-class (compiler-value-class ctx receiver))]
          (when (Modifier/isPublic (.getModifiers owner))
            (try
              (let [[^java.lang.reflect.Method method & others]
                    (Reflector/getMethods owner 0 (munge (subs (name member) 1)) false)]
                ;; Use the erased return class of the method selected by the compiler.
                (when (and method (empty? others) (Modifier/isPublic (.getModifiers (.getDeclaringClass method))))
                  (let [return-class (.getReturnType method)]
                    (when-not (.isPrimitive return-class) (.getName return-class)))))
              (catch LinkageError _ nil)
              (catch SecurityException _ nil))))))))

(defn- widen-loop-integer-growth [env ty]
  (when (and (= :union (:t ty)) (not (:platform ty)))
    (let [members (t/members env ty)]
      (when (and (some :int-range members)
                 (every? #(and (= :prim (:t %)) (= :int (:name %)) (not (:platform %))
                               (or (:fixed-int? %) (some-> (fixed-integer-interval %) fixed-long-bounds?)))
                         members))
        (t/with-assumption t/fixed-integer-type (t/assumption ty))))))

(declare ^:private plain-proof-symbol)

(defn- sentinel-loop-branches [ctx form]
  (let [head (proofs/stable-proof-head ctx form)
        args (args-of form)]
    (case head
      clojure.core/if (when (= 3 (count args))
                        [(first args) (rest args)])
      clojure.core/cond (when (and (<= 2 (count args)) (even? (count args)))
                          [(first args) (map second (partition 2 args))])
      nil)))

(defn- direct-loop-recur [node arity]
  (when (and (= :list (:op node)) (empty? (:directives node)) (not (env/tag-node node))
             (= 'recur (plain-proof-symbol (first (:children node))))
             (= arity (count (args-of node))))
    (args-of node)))

(defn- sentinel-upper-bound [ctx node]
  (let [type (local-type ctx (:val node))]
    (when-not (t/assumption type)
      (if-let [[lo hi] (fixed-integer-bounds ctx type)]
        (when (<= 0 lo hi Integer/MAX_VALUE) hi)
        (when (counted-vector-source ctx node) Integer/MAX_VALUE)))))

(defn- sentinel-loop-limits [scope scoped pairs body]
  (when (and (::rectangular-sizes scope) (= 1 (count body))
             (not (:guards-disabled? scope)) (not (::opaque-root-redefs? scope)))
    (when-let [[test [exit & others]] (sentinel-loop-branches scoped (first body))]
      (let [names (mapv (comp plain-proof-symbol first) pairs)
            slots (zipmap names (range))
            value? #(or (literal-node? %) (plain-proof-symbol %))
            recurs (mapv #(direct-loop-recur % (count pairs)) (remove value? others))
            tests (if (= 'clojure.core/or (proofs/stable-proof-head scoped test)) (args-of test) [test])]
        ;; All back edges must follow the first test. A direct return cannot expand into a recur.
        (when (and (value? exit) (seq recurs) (every? some? recurs)
                   (every? simple-symbol? names) (= (count names) (count slots)))
          (letfn [(limit [index size]
                    (let [name (plain-proof-symbol index)
                          slot (get slots name)
                          size-name (plain-proof-symbol size)
                          size-id (get-in scope [:binding-ids size-name])
                          init (when (some? slot) (second (nth pairs slot)))
                          unit-step? (fn [node]
                                       (or (= name (plain-proof-symbol node))
                                           (and (= 'clojure.core/inc (proofs/stable-proof-head scoped node))
                                                (= 1 (count (args-of node)))
                                                (= name (plain-proof-symbol (first (args-of node)))))))]
                      (when (and (contains? (::rectangular-sizes scope) size-id)
                                 (not (contains? slots size-name))
                                 (literal-node? init) (int? (:val init)) (zero? (:val init))
                                 (every? #(unit-step? (nth % slot)) recurs))
                        (when-let [upper (sentinel-upper-bound scope size)]
                          [slot [size-id upper]]))))]
            (into {}
                  (keep (fn [check]
                          (when (and (= 'clojure.core/= (proofs/stable-proof-head scoped check))
                                     (= 2 (count (args-of check))))
                            (let [[a b] (args-of check)]
                              (or (limit a b) (limit b a))))))
                  tests)))))))

(defmethod special 'loop [ctx node _]
  (let [[bindings & body] (args-of node)
        _ (check-binding-pairs! ctx node bindings)
        pairs (vec (partition 2 (:children bindings)))
        scope (dissoc ctx ::binding-stop)
        bind-local (fn [c p ty compiler-class]
                     (cond-> (bind-pattern c p ty)
                       compiler-class (assoc-in [:compiler-local-classes (:val p)] compiler-class)
                       compiler-class (update ::compiler-receiver-hints (fnil conj #{}) (:val p))))
        ;; Initializers have let-like scope and are checked exactly once.
        [initial slots] (reduce (fn [[c slots] [p init]]
                                  (let [ty (widen (infer (non-tail c) init))
                                        ;; The initializer's compiler class survives recur for reference locals.
                                        compiler-class (when (and (= :sym (:op p)) (not (env/tag-node p)))
                                                         (if (and (= :sym (:op init))
                                                                  (contains? (:locals c) (:val init)))
                                                           (let [tag (env/tag-node init)]
                                                             (when (and tag (not (env/primitive-tag? tag)))
                                                               (env/hint-class (:file c) tag)))
                                                           (or (logical-compiler-class c init)
                                                               (compiler-instance-method-class c init))))]
                                    [(bind-local (cond-> (note-binding-stop c ty)
                                                  (not= t/never ty) (java-success-context init))
                                                 p ty compiler-class)
                                     (conj slots [p ty compiler-class])]))
                                [scope []] pairs)
        scope (if (get-in ctx [:env :strict-nil])
                (reduce-kv (fn [c sym type]
                             ;; A recur can replace loop locals, but not a captured binding.
                             (if-let [id (get-in scope [:binding-ids sym])]
                               (if (identical? id (get-in initial [:binding-ids sym]))
                                 (assoc-in c [:locals sym] type)
                                 c)
                               c))
                           scope (:locals initial))
                scope)
        stopped (::binding-stop initial)
        limits (when-not stopped (sentinel-loop-limits scope initial pairs body))
        bind-loop (fn [ts calls]
                    (reduce-kv (fn [c i [p _ compiler-class]]
                                 (if-let [[size upper :as limit] (get limits i)]
                                   ;; The counter starts within the limit and each back edge follows i != size.
                                   (let [c (bind-local c p (t/fixed-int-range 0 (inc upper)) compiler-class)
                                         id (get-in c [:binding-ids (:val p)])]
                                     (-> c
                                         (assoc-in [::loop-index-limits id] limit)
                                         (update ::padded-index-bounds (fnil conj #{}) [size id])))
                                   (bind-local c p (nth ts i) compiler-class)))
                               (assoc scope :recur-target {:arity (count ts) :calls calls}) slots))
        ;; Join back edges, not just initializers: recur can change a local's
        ;; type. Bound structural growth and keep trial diagnostics/caches local.
        stable (when-not stopped
                 (binding [*types* nil *diags* (atom [])
                           *trust* (atom {:cast 0 :any 0 :ignore 0})
                           *ignores* (atom [])]
                   (with-return-fork
                    (loop [ts (mapv second slots) n 0]
                     (let [calls (atom [])
                           _ (infer-body (assoc (bind-loop ts calls) :quiet true) body)
                           next-ts (mapv (fn [i ty]
                                           (if (contains? limits i)
                                             ty
                                             (let [joined (widen (apply t/union ty (map #(nth % i) @calls)))]
                                               ;; Repeated vector appends may grow the shape on every back edge.
                                               (or (when (and (>= n 2) (not= ty joined))
                                                     (or (widen-collection-growth (:env ctx) joined)
                                                         ;; Widen just before the final back-edge check.
                                                         (when (>= n 6)
                                                           (widen-loop-integer-growth (:env ctx) joined))))
                                                   joined))))
                                         (range (count ts)) ts)]
                       (cond
                         (= ts next-ts) ts
                         (= 7 n)
                         (let [unknown (unknown-at ctx (first (:children node)) t/unknown :loop-analysis-budget nil)
                               widened (mapv (fn [before after] (if (= before after) before unknown)) ts next-ts)]
                           ;; Check once with the widened inputs before retaining any stable locals.
                           (if (every? #(= t/unknown %) widened)
                             widened
                             (recur widened (inc n))))
                         (> n 7)
                         (let [unknown (unknown-at ctx (first (:children node)) t/unknown :loop-analysis-budget nil)]
                           (vec (repeat (count ts) unknown)))
                         :else (recur next-ts (inc n))))))))]
    (if stopped
      (infer-bound-body initial body nil)
      (infer-body (bind-loop stable nil) body))))

(defmethod special 'recur [ctx node _]
  (let [analysis (non-tail ctx)
        inputs (mapv #(infer analysis %) (args-of node))
        {:keys [arity calls crosses-try? non-tail?]} (:recur-target ctx)]
    (cond
      non-tail? (report! ctx node "TSP420-02" "recur is not in tail position")
      crosses-try? (report! ctx node "TSP420-02" "recur cannot cross a try boundary")
      (and arity (not= arity (count inputs)))
      (report! ctx node "TSP2554" (str "recur expects " arity " argument(s), got " (count inputs)))
      (and calls (not-any? #{t/never} inputs)) (swap! calls conj inputs)))
  t/never)

(defmethod special 'while [ctx node _]
  (let [[test & body] (args-of node)]
    (if test
      (let [recur-form {:op :list :synthetic true :children [{:op :sym :val 'recur}]}
            branch {:op :list :synthetic true
                    :children (into [{:op :sym :val 'clojure.core/when} test] (concat body [recur-form]))}
            loop-form {:op :list :synthetic true
                       :children [{:op :sym :val 'clojure.core/loop} {:op :vector :children []} branch]}]
        (special ctx loop-form 'loop))
      (do (report! ctx node "TSP2554" "while expects a test")
          t/unknown))))

(doseq [[head value] {'true? true 'false? false}]
  (defmethod special head [ctx node _]
    (let [args (args-of node)
          [actual :as inputs] (mapv #(eff ctx (infer ctx %)) args)]
      (cond
        (not= 1 (count inputs))
        (do (report! ctx node "TSP2554" (str head " expects one argument")) t/unknown)
        (= t/never actual) t/never
        (:guards-disabled? ctx) t/unknown
        :else (let [[yes no] (guards/split (:env ctx) [:boolean-identity value] actual)]
                (cond
                  (= t/never yes) (t/lit false)
                  (= t/never no) (t/lit true)
                  :else (t/prim :boolean)))))))

(defmethod special 'throw [ctx node _]
  (let [[exception :as args] (args-of node)]
    (if (= 1 (count args))
      ;; The JVM also accepts a null reference here and raises an NPE.
      (assignable! ctx exception (infer ctx exception)
                   (t/union (t/class-type "java.lang.Throwable") t/nil-t))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "throw expects exactly one argument"))))
  t/never)

(defmethod special 'assert [ctx node _]
  (if (= 'assert (t/core-name (:file ctx) (:val (first (:children node)))))
    (let [[test message :as args] (args-of node)
          mode (get-in ctx [:opts :assert-mode])]
      (cond
        (not (<= 1 (count args) 2))
        (do (when-not (= :disabled mode) (run! #(infer ctx %) args))
            (report! ctx node "TSP2554" "assert expects one or two arguments")
            t/nil-t)

        (= :disabled mode) t/nil-t

        :else
        (let [[success failure] (condition-contexts ctx test)]
          (check-assertion-shape! ctx test message)
          (when (and message failure)
            (infer failure message))
          (when (and (= :enabled mode) success)
            (when-let [continuation (form-continuation ctx node)]
              (vreset! continuation success)))
          (if (and (= :enabled mode) (nil? success)) t/never t/nil-t))))
    t/unknown))

(doseq [h '[some? nil?]]
  (defmethod special h [ctx node head]
    (let [[ty :as types] (mapv #(t/allow-platform-nil (infer ctx %)) (args-of node))]
      (cond
        (not= 1 (count types))
        (do (report! ctx node "TSP2554" (str head " expects one argument")) t/unknown)

        (= t/never ty) t/never

        :else
        (let [env (:env ctx)]
          (cond
            (= t/never (t/remove-nil env ty)) (t/lit (= head 'nil?))
            (= t/never (nil-part env ty)) (t/lit (= head 'some?))
            :else (t/prim :boolean)))))))
