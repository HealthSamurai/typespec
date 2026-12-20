(in-ns 'typespec.check)

(defn- parse-failure-reason [ctx init operator]
  (case operator
    clojure.core/parse-long
    (if (#{:may-overflow :positive-may-overflow} (:decimal-text (get (:locals ctx) (plain-local ctx (second (:children init))))))
      "parse-long can return nil when the digits exceed the signed 64-bit range"
      "parse-long returns nil for invalid integers or values outside the signed 64-bit range")
    clojure.core/parse-double "parse-double returns nil for invalid floating-point text"
    clojure.core/parse-boolean "parse-boolean returns nil unless the text is \"true\" or \"false\""
    clojure.core/parse-uuid "parse-uuid returns nil for invalid UUID text"
    nil))

(defn- unary-nil-reason [ctx form operator]
  (when (and (= 2 (count (:children form))) (not (:guards-disabled? ctx))
             (not (::opaque-root-redefs? ctx)))
    (case operator
      clojure.core/class "class returns nil when its argument is nil"
      clojure.core/ex-message "ex-message returns nil for exceptions without a message and for non-throwables"
      clojure.core/keyword "keyword returns nil unless its argument is a string, symbol or keyword"
      nil)))

(defn- why-of [ctx init ty]
  (cond
    (= :sym (:op init)) (get-in ctx [:why (:val init)])
    (and (::lookup-default (meta ty)) (= :list (:op init))
         (or (= :kw (:op (first (:children init))))
             (#{'clojure.core/get 'clojure.core/get-in} (proofs/stable-proof-head ctx init))))
    (str (parse/unparse (first (:children init))) " returns " (t/show ty)
         ". The default replaces a missing key but preserves a stored nil")
    (and (= :list (:op init)) (= :kw (:op (first (:children init)))) (second (:children init))
         (t/nilable? (:env ctx) ty))
    (let [k (:val (first (:children init)))
          mty (quietly ctx (second (:children init)))]
      (when (= :opt (:status (lookup-key ctx mty k)))
        (str k " is optional in " (t/show (t/remove-nil (:env ctx) mty)))))
    (and (= :list (:op init)) (= :sym (:op (first (:children init)))) (t/nilable? (:env ctx) ty))
    (let [operator (proofs/stable-proof-head ctx init)]
      (cond
        (string-parsers operator) (parse-failure-reason ctx init operator)

        (#{'clojure.string/index-of 'clojure.string/last-index-of} operator)
        (str (parse/unparse (first (:children init))) " returns nil when no match is found")

        :else (or (unary-nil-reason ctx init operator)
                  (str (parse/unparse (first (:children init))) " returns " (t/show ty)))))))

(def ^:private compiler-tagged-fns '#{str subs name format})

(defn- source-constructor [env sym]
  (let [constructors (:constructor-macros env)]
    (when (pos? (count constructors))
      (or (get constructors sym)
          (get constructors (get (:var-imports env) sym))))))

(defn- dotted-constructor-symbol [sym]
  (when (simple-symbol? sym)
    (let [text (name sym)]
      (when (and (> (count text) 1) (str/ends-with? text ".") (not (str/starts-with? text ".")))
        (symbol (subs text 0 (dec (count text))))))))

(defn- constructor-form-class [ctx node]
  (when (= :list (:op node))
    (let [[head target] (:children node)
          name (:val head)
          class-symbol (if (= 'new name)
                         (when (= :sym (:op target)) (:val target))
                         (dotted-constructor-symbol name))]
      (when (and class-symbol (not (contains? (:locals ctx) name)))
        (t/resolve-class (get-in ctx [:file :imports]) class-symbol)))))

(defn- proxy-parents [ctx node]
  (let [[parents arguments] (args-of node)]
    (when (and (= :vector (:op parents) (:op arguments)) (seq (:children parents)))
      (let [[primary & interfaces :as names] (mapv #(class-symbol-name ctx %) (:children parents))]
        (when (and primary (every? #(some-> ^Class (t/load-class %) .isInterface) interfaces))
          names)))))

(declare ^:private reify-result-type ^:private compiler-value-class)

(defn- logical-compiler-form? [ctx node]
  (and (= :list (:op node)) (empty? (:directives node)) (not (env/tag-node node))
       (#{'clojure.core/and 'clojure.core/or}
        (proofs/guard-symbol ctx (first (:children node))))))

(defn- logical-compiler-class [ctx node]
  (when (logical-compiler-form? ctx node)
    ;; The macros expand to nested if expressions. Literal nil arms can
    ;; share the Java class of the other arm, but unknown arms cannot.
    (let [operands (remove #(and (= :nil (:op %)) (literal-node? %)) (args-of node))
          [class-name & others] (map #(compiler-value-class ctx %) operands)]
      (when (and class-name (not (t/primitives class-name))
                 (every? #(= class-name %) others))
        class-name))))

(defn- var-reference-target [[target & more]]
  (when (and (= :sym (:op target)) (empty? more)) target))

(defn- literal-var-reference? [ctx {:keys [op children] :as node}]
  (case op
    :var (some? (var-reference-target children))
    :list (and (= 'var (:val (first children))) (= 'var (proofs/builtin-head ctx node))
               (some? (var-reference-target (next children))))
    false))

(defn- compiler-hinted-var-return? [ctx node]
  (when-not (contains? (:locals ctx) (:val node))
    (let [full (:sym (resolve-var (assoc ctx :quiet true) (:val node) node))]
      (or (:class (source-constructor (:env ctx) full))
          (:hinted-function (env/unique-var-initializer (:env ctx) full))
          (core/stdlib-tagged? full)
          (get-in (:env ctx) [:vars full :tagged?])))))

(defn- compiler-knows?
  "Does the Clojure compiler know the class of this expression (so the call is not reflective)?"
  [ctx node]
  (boolean
   (or (env/tag-node node)
       (#{:str :num :bool} (:op node))
       (literal-var-reference? ctx node)
       (and (= :sym (:op node))
            (or (contains? (:hinted ctx) (:val node))
                (class-symbol-name ctx node)
                (compiler-static-field-class ctx (:val node))
                (compiler-var-class ctx (:val node))))
       (when (= :list (:op node))
         (let [h (first (:children node))]
           (when (= :sym (:op h))
             (let [n (name (:val h))]
               (or (and (nil? (namespace (:val h)))
                        (or (str/starts-with? n ".") (str/ends-with? n ".") (= "new" n)
                            (compiler-tagged-fns (:val h))))
                   (case (proofs/builtin-head ctx node)
                     proxy (proxy-parents ctx node)
                     reify (reify-result-type ctx node)
                     (if doto) (compiler-value-class ctx node)
                     nil)
                   (java-static? ctx (:val h))
                   (compiler-hinted-var-return? ctx h)))))))))

(defn- clone-compiler-class [class-name]
  (when-let [^Class array (some-> class-name t/load-class)]
    (when-let [^Class component (.getComponentType array)]
      ;; RT.aclone has one Object[] overload for all reference arrays.
      (if (.isPrimitive component) class-name "[Ljava.lang.Object;"))))

(defn- compiler-constant-form? [ctx node]
  (if (seq (:meta node))
    false
    (case (:op node)
      (:kw :str :num :bool :char :nil :regex :quote) true
      (:vector :map :set)
      (let [children (map #(compiler-constant-form? ctx %) (:children node))]
        (cond (every? true? children) true
              (some false? children) false))
      :sym (when (plain-local ctx node) false)
      :list (when (= 'quote (:val (first (:children node)))) true)
      nil)))

(defn- compiler-vector-class [ctx node]
  (when (= :vector (:op node))
    (case (compiler-constant-form? ctx node)
      true "clojure.lang.APersistentVector"
      false "clojure.lang.IPersistentVector"
      nil)))

(defn- compiler-call-return-class [ctx callee argc]
  (when-let [sym (proofs/guard-symbol ctx callee)]
    (or (core/stdlib-return-class sym)
        (let [env (:env ctx)
              {:keys [parts pfile tagged?]} (get-in env [:vars sym])]
          (when (and tagged? (proofs/stable-proof-var? env sym))
            (env/compiler-return-class pfile parts argc))))))

(defn- compiler-value-class [ctx node]
  (if-let [tag (env/tag-node node)]
    (or (constructor-form-class ctx node) (env/hint-class (:file ctx) tag))
    (cond
      (literal-var-reference? ctx node) "clojure.lang.Var"
      (= :sym (:op node))
      (or (get-in ctx [:compiler-local-classes (:val node)])
          (when (class-symbol-name ctx node) "java.lang.Class")
          (compiler-static-field-class ctx (:val node))
          (compiler-var-class ctx (:val node)))
      :else
      (let [head (proofs/builtin-head ctx node)
            imports (get-in ctx [:file :imports])]
        (case head
          (and or) (logical-compiler-class ctx node)
          aclone (when (= 2 (count (:children node)))
                   (clone-compiler-class (compiler-value-class ctx (second (:children node)))))
          doto (let [receiver (second (:children node))]
                 (when (and (= :list (:op receiver)) (not (env/tag-node receiver))
                            (or (= 'new (proofs/builtin-head ctx receiver))
                                (dotted-constructor-symbol (:val (first (:children receiver))))))
                   (compiler-value-class ctx receiver)))
          new (let [class-node (first (args-of node))]
                (when (= :sym (:op class-node))
                  (t/resolve-class imports (:val class-node))))
          if (let [[_ then else & extra] (args-of node)]
               (when (and else (empty? extra))
                 (let [then-class (compiler-value-class ctx then)]
                   (when (and then-class (= then-class (compiler-value-class ctx else)))
                     then-class))))
          (or (compiler-vector-class ctx node)
              (get builtins/array-constructors head)
              (when (= :list (:op node))
                (let [callee (first (:children node))
                      sym (:val callee)]
                  (if-let [class-sym (dotted-constructor-symbol sym)]
                    (t/resolve-class imports class-sym)
                    (compiler-call-return-class ctx callee (dec (count (:children node)))))))))))))

(defn- inline-partial-callback? [ctx node]
  (when (and (= :list (:op node)) (= 3 (count (:children node))))
    (let [[_ target callback] (:children node)]
      (and (= :sym (:op target)) (#{:list :fn-lit} (:op callback))
           (= 'partial (proofs/builtin-head ctx node)) (not (:guards-disabled? ctx))
           (let [operator (proofs/guard-symbol ctx target)]
             (case operator
               (clojure.core/some clojure.core/every? clojure.core/not-every?
                clojure.core/not-any? clojure.core/run! clojure.core/group-by clojure.core/trampoline)
               (proofs/stable-collection-callable? ctx operator)
               clojure.core/map (proofs/stable-map? ctx)
               clojure.core/pmap (proofs/stable-pmap? ctx)
               clojure.core/mapcat (proofs/stable-mapcat? ctx)
               clojure.core/mapv (proofs/stable-mapv? ctx)
               (clojure.core/filter clojure.core/remove clojure.core/filterv
                clojure.core/keep clojure.core/keep-indexed clojure.core/map-indexed
                clojure.core/take-while clojure.core/drop-while clojure.core/split-with clojure.core/partition-by)
               (proofs/stable-collection-callable? ctx operator)
               false))
           (empty? (:directives target)) (not (env/tag-node target))
           (inline-callback? ctx callback) (not (env/tag-node callback))
           (proofs/stable-collection-callable? ctx 'clojure.core/partial)
           (= 1 (count (fn-bodies (callback-form ctx callback))))
           (not (source-contains? :directives callback))))))

(defn- local-callback [ctx node & [partial-callback?]]
  {:ctx ctx :node node :bodies (when-not partial-callback? (fn-bodies (callback-form ctx node)))
   :partial-callback? partial-callback? :types (atom {}) :checked-branches (volatile! #{})
   :case-observations (or *case-observations* (volatile! {}))
   :owns-case-observations? (nil? *case-observations*)})

(defn- callback-local-type [callback]
  (with-meta {:t :fn} {::deferred-callback callback}))

(defn- callback-scope [{:keys [ctx group-scope]}]
  (if group-scope @group-scope ctx))

(defn- local-transducer [ctx node]
  (when-not (env/tag-node node)
    (get-in ctx [:local-transducers (plain-local ctx node)])))

(defn- capture-transducer [ctx node pending]
  (or (local-transducer ctx node)
      (when (known-transducer-form? ctx node)
        (let [capture (dissoc ctx :pending-callbacks :pending-transducers)
              type (probe capture #(transducer-construction % node))
              transducer {:ctx capture :node node :type type :used? (volatile! false)}]
          (vswap! pending conj transducer)
          transducer))))

(defn- normal-guard-parts [env [operation bound :as plan] member]
  (case operation
    (:count-equal :count-less)
    ;; A callee can mutate a Java collection after checking its size.
    (if (stable-count-shape? member)
      ((if (= :count-equal operation) guards/count-parts guards/count-order-parts) bound member)
      [member member])
    (mapv #(when-not (= t/never %) %) (guards/split env plan member))))

(defn- checked-call-success-context [ctx node]
  (let [env (:env ctx)
        summaries (:normal-guards env)]
    (if-let [{:keys [arity checks]}
             (when (and (seq summaries) (= :list (:op node))
                        (not (:guards-disabled? ctx))
                        (empty? (:directives node)) (not (env/tag-node node)))
               (let [operator (first (:children node))
                     sym (proofs/guard-symbol ctx operator)]
                 (when-let [summary (get summaries sym)]
                   (when (root-initialized? ctx sym (get-in env [:var-declarations sym :initializers]) operator)
                     summary))))]
      (let [args (args-of node)]
        (if (= arity (count args))
          (reduce (fn [ctx {:keys [index path plan branch]}]
                    (let [subject (reduce (fn [form key]
                                            {:op :list :children [{:op :kw :val key} form]})
                                          (nth args index) path)
                          parts (refine-path ctx subject (partial normal-guard-parts env plan))]
                      (or (get parts branch) ctx)))
                  ctx checks)
          ctx))
      ctx)))

(defn- java-instance-success-context [ctx node]
  (let [[operator receiver member] (:children node)
        sym (:val operator)
        n (when (and (= :sym (:op operator)) (simple-symbol? sym)) (name sym))]
    (if (and (not (:guards-disabled? ctx)) (= :list (:op node))
             n (.startsWith ^String n ".") (not= ".." n) (empty? (:directives operator))
             (= sym (proofs/builtin-head ctx node))
             (or (not= "." n) (and member (not (dot-static-class ctx receiver)))))
      (let [local (plain-local ctx receiver)
            type (get-in ctx [:locals local])
            field (when-let [owner (and local (:enclosing-source-class ctx))]
                    (get-in ctx [:env :source-class-imports :instance-fields owner (munge (name local))]))]
        (if (and local (or (nil? field) (:final? field))
                 (or (:platform type) (#{:nil :union :unknown} (:t type))))
          (let [present (t/non-nil-leaf (t/remove-nil (:env ctx) type))]
            (if (= t/never present) ctx (assoc-in ctx [:locals local] present)))
          ctx))
      ctx)))

(def ^:private eager-java-proof-heads
  '#{= not= < <= > >= int long short byte double float char boolean not zero? pos? neg?})

(defn- java-success-context
  ([ctx node] (java-success-context ctx node nil))
  ([ctx node outcome]
   (if (and (= :list (:op node)) (get-in ctx [:env :strict-nil]) (not (:guards-disabled? ctx)))
     (letfn [(refine [ctx node outcome depth]
               (if (and (< depth 4) (= :list (:op node)))
                 (let [head (proofs/builtin-head ctx node)
                       args (rest (:children node))]
                   (cond
                     (or (and (= 'and head) (true? outcome)) (and (= 'or head) (false? outcome)))
                     (reduce #(refine %1 %2 outcome (inc depth)) ctx (take 16 args))
                     (#{'and 'or} head) (refine ctx (first args) nil (inc depth))
                     (eager-java-proof-heads head)
                     (reduce #(refine %1 %2 nil (inc depth)) ctx (take 16 args))
                     :else (java-instance-success-context ctx node)))
                 ctx))]
       (refine ctx node outcome 0))
     ctx)))
