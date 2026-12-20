(in-ns 'typespec.check)

(defmethod special 'identity [ctx node _]
  (core-unary-result ctx node identity))

(doseq [[head class-name] t/primitive-array-casts]
  (defmethod special head [ctx node _]
    (let [[arg :as args] (args-of node)
          [source] (mapv #(infer ctx %) args)]
      (if (= 1 (count args))
        (runtime-cast-result ctx arg class-name (eff ctx source))
        (do (report! ctx node "TSP2554" (str head " expects one argument")) t/unknown)))))

(defmethod special 'cast [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (if (and (= 2 (count inputs)) (= t/nil-t (first inputs))) t/never result)))

(defmethod special 'var-get [ctx node _]
  (let [[inputs fallback] (core-call-result ctx node)]
    (if (= 1 (count inputs))
      (refine-unary-result ctx (first inputs) fallback #(referenced-var-value ctx node % fallback))
      fallback)))

(defmethod special 'make-hierarchy [ctx node _]
  (let [[inputs fallback] (core-call-result ctx node)]
    (if (empty? inputs)
      (assoc empty-map-shape :req {:parents empty-map-shape
                                  :descendants empty-map-shape
                                  :ancestors empty-map-shape})
      fallback)))

(defmethod special 'derive [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (when (and (= 2 (count inputs)) (not= t/never result))
      (doseq [[arg type role] (map vector (args-of node) inputs ["child" "parent"])
              :when (some #(false? (t/name-qualification %))
                          (t/members (:env ctx) (eff ctx type)))]
        (report! ctx arg "TSP2345" (str "derive in the global hierarchy expects a namespace-qualified " role " name"))))
    result))

(defmethod special 'descendants [ctx node _]
  (let [[inputs result] (core-call-result ctx node)
        env (:env ctx)]
    (when (and (#{1 2} (count inputs)) (not= t/never result)
               (some #(guards/proves? env % (t/class-type "java.lang.Class"))
                     (t/members env (eff ctx (peek inputs)))))
      (report! ctx (peek (args-of node)) "TSP2345" "descendants does not accept a Class as its tag"))
    result))

(defn- known-interned-var? [ctx sym node]
  (let [ns-sym (symbol (namespace sym))
        initializers (:initializers (get (:var-declarations (:env ctx)) sym))]
    (or (root-initialized? ctx sym initializers node)
        (contains? (core/stdlib-publics ns-sym) (symbol (name sym))))))

(defmethod special 'find-var [ctx node _]
  (let [[inputs result] (core-call-result ctx node)
        env (:env ctx)]
    (if (= 1 (count inputs))
      (let [input (first inputs)]
        (when (some #(and (false? (t/name-qualification %))
                          (t/sub? env % (t/prim :symbol)))
                    (t/members env input))
          (report! ctx (first (args-of node)) "TSP2345" "find-var expects a namespace-qualified symbol"))
        (refine-unary-result ctx input result
                             #(let [sym (:val %)]
                                (when (and (= :lit (:t %)) (qualified-symbol? sym)
                                           (known-interned-var? ctx sym node))
                                  (var-object-type sym)))))
      result)))

(defmethod special 'requiring-resolve [ctx node _]
  (let [env (:env ctx)]
    (core-unary-result
     ctx node
     (fn [member]
       (when (and (= :lit (:t member)) (qualified-symbol? (:val member)))
         (let [sym (:val member)
               ns-sym (symbol (namespace sym))]
           ;; A quoted alias is looked up through the caller's dynamic *ns*.
           (when (and (= sym (env/resolve-sym (:file ctx) sym))
                      (or (known-interned-var? ctx sym node)
                          (and (not= ns-sym (get-in ctx [:file :ns]))
                               (contains? (:var-imports env) sym))))
             (var-object-type sym))))))))

(doseq [[head arities] '{resolve #{1 2} ns-resolve #{2 3}}]
  (defmethod special head [ctx node _]
    (let [[inputs result] (core-call-result ctx node)
          env (:env ctx)
          variable (t/union (t/class-type "clojure.lang.Var") t/nil-t)]
      (if (and (arities (count inputs)) (not= t/never result))
        (refine-unary-result ctx (peek inputs) result
                             #(when (and (true? (t/name-qualification %))
                                         (t/sub? env % (t/prim :symbol)))
                                variable))
        result))))

(defmethod special 'force [ctx node _]
  (core-unary-result ctx node
                     (fn [member]
                       (or (:delay-result member)
                           (when (or (#{:lit :nil} (:t member)) (:future-result member)) member)))))

(defmethod special 'bound-fn* [ctx node _]
  (core-unary-result ctx node #(if (#{:fn :all} (:t %)) (function-result %) (t/prim :fn))))

(defn- constant-function [input]
  (let [value (dissoc input :fresh)]
    (if (= t/never value)
      value
      (t/with-assumption ^{::t/fn-instance true} {:t :fn :arities [{:params [] :rest t/any :ret value}]}
                         (t/assumption value)))))

(doseq [head '[parse-long parse-double parse-boolean parse-uuid]]
  (defmethod special head [ctx node _]
    (let [ctx (cond-> ctx (unary-string-parser ctx node) (assoc ::parser-call node))
          result (core-unary-result ctx node (unary-callback-refiners head))
          [_ id parser] (when (::successful-parses ctx) (guarded-input ctx node))]
      (cond
        (and parser (contains? (::successful-parses ctx) [id parser]))
        (t/remove-nil (:env ctx) result)
        (and (t/nilable? (:env ctx) result) (unary-string-parser ctx node))
        (vary-meta result assoc ::t/nil-reason :parse-failure)
        :else result))))

(defn- qualified-name-type [kind qualified?]
  (cond-> (t/prim kind) (some? qualified?) (assoc :qualified? qualified?)))

(defn- converted-identifier [kind member]
  (merge (qualified-name-type kind (t/name-qualification member))
         (select-keys member [::t/identifier-namespace ::t/identifier-name])))

(defn- named-constructor-result [ctx inputs fallback kind construct single-result]
  (let [env (:env ctx)]
    (case (count inputs)
      1 (refine-unary-result ctx (first inputs) fallback single-result)
      2 (let [[qualifier local-name] (mapv #(t/resolve-t env (eff ctx %)) inputs)
              value (:val qualifier)
              simple? (= :nil (:t qualifier))
              exact-scope? (and (= :lit (:t qualifier)) (string? value))
              exact-name? (= :lit (:t local-name))
              string-type (t/prim :string)
              qualified? (guards/proves? env qualifier string-type)]
          (t/with-assumption
           (cond
             (some #{t/never} [qualifier local-name]) t/never
             (not (guards/proves? env local-name string-type)) fallback
             (and (or simple? exact-scope?) exact-name?) (t/lit (construct value (:val local-name)))
             (or simple? qualified? (guards/proves? env qualifier (t/union string-type t/nil-t)))
             (cond-> (qualified-name-type kind (cond simple? false qualified? true))
               exact-scope? (assoc ::t/identifier-namespace value)
               exact-name? (assoc ::t/identifier-name (:val local-name)))
             :else fallback)
           (some t/assumption inputs)))
      fallback)))

(defn- keyword-member-result [member]
  (let [value (:val member)]
    (case (:t member)
      :lit (if (or (string? value) (ident? value)) (t/lit (keyword value)) t/nil-t)
      (:nil :map :map-of :coll :atom) t/nil-t
      :prim (case (:name member)
              (:keyword :symbol) (converted-identifier :keyword member)
              :string (t/prim :keyword)
              :fn nil
              t/nil-t)
      nil)))

(defn- symbol-member-result [member]
  (let [value (:val member)]
    (cond
      (and (= :lit (:t member)) (or (string? value) (ident? value))) (t/lit (symbol value))
      (and (= :prim (:t member)) (#{:keyword :symbol} (:name member)))
      (converted-identifier :symbol member)
      (seq (:var-symbols member))
      (apply t/union (map t/lit (:var-symbols member)))
      (and (= :class (:t member)) (= "clojure.lang.Var" (:name member)))
      (qualified-name-type :symbol true))))

(defn- name-member-result [member]
  (let [local-name (::t/identifier-name member)
        value (:val member)]
    (cond
      (some? local-name) (t/lit local-name)
      (and (= :lit (:t member)) (or (string? value) (ident? value))) (t/lit (name value))
      (::t/nonempty-name? member) (length/with-bounds (t/prim :string) 1 nil))))

(defn- keyword-call-result [ctx inputs fallback]
  (let [result (named-constructor-result ctx inputs fallback :keyword keyword keyword-member-result)
        input (first inputs)]
    (if (and (= 1 (count inputs)) (t/nilable? (:env ctx) result))
      (let [origin (when (= :unknown (:t input)) (t/unknown-source input))
            message (case (:reason origin)
                      :untyped-parameter "parameter has no declared input type for keyword"
                      :missing-extern "external call has no declared return type for keyword"
                      nil)]
        (if (and message (:pos origin))
          (vary-meta result assoc ::t/nil-reason (:reason origin)
                     ::nil-note (assoc (select-keys origin [:file :pos]) :message message))
          (vary-meta result assoc ::t/nil-reason :keyword-conversion)))
      result)))

(defn- naming-call-result [ctx operator inputs fallback]
  (case operator
    clojure.core/name (refine-unary-result ctx (first inputs) fallback name-member-result)
    clojure.core/namespace (refine-unary-result ctx (first inputs) fallback namespace-member-result)
    clojure.core/keyword (keyword-call-result ctx inputs fallback)
    clojure.core/symbol (named-constructor-result ctx inputs fallback :symbol symbol symbol-member-result)))

(defmethod special 'do [ctx node _]
  (when-let [[target operator] (::env/source-do-call node)]
    (record-var-use! ctx target operator :call))
  (infer-body (dissoc ctx ::callback-result) (args-of node) (::callback-result ctx) (form-continuation ctx node)))

(defn- try-boundary [ctx]
  ;; Cleanup prevents jumps to the enclosing target. Never feed such
  ;; arguments back into the enclosing loop's fixed point.
  (cond-> ctx (:recur-target ctx) (assoc :recur-target {:crosses-try? true})))

(defn- thunk-body [ctx]
  (assoc (dissoc ctx ::expected-npe) :recur-target {:arity 0}))

(defmethod special 'time [ctx node _]
  (let [[expr & more :as args] (args-of node)]
    (if (and expr (empty? more))
      (infer (non-tail ctx) expr)
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "time expects one expression")
          t/unknown))))

(doseq [[head class-name result-key] '[[future "java.util.concurrent.Future" :future-result]
                                       [delay "clojure.lang.Delay" :delay-result]]]
  (defmethod special head [ctx node _]
    (let [value (infer-body (thunk-body ctx) (args-of node))]
      (assoc (t/class-type class-name) result-key (dissoc value :fresh)))))

(def ^:private promise-type
  ;; The reify class name is generated by the running Clojure version.
  (assoc (t/class-type (.getName (class (promise)))) :as "clojure.lang.IBlockingDeref"))

(defmethod special 'promise [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (if (empty? inputs) promise-type result)))

(defmethod special 'gensym [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (if (and (<= (count inputs) 1) (= :symbol (:name result))
             (not (:guards-disabled? ctx))
             (proofs/stable-collection-callable? ctx 'clojure.core/gensym)
             (proofs/stable-collection-callable? ctx 'clojure.core/str))
      ;; gensym appends a JVM-generated decimal ID even when the prefix is empty.
      (assoc result ::t/nonempty-name? true)
      result)))

(defn- literal-str-part? [{:keys [t val platform]}]
  ;; Only stringify known scalars, never arbitrary objects from user code.
  (and (not platform)
       (or (= t :nil)
           (and (= t :lit)
                (or (string? val) (keyword? val) (symbol? val)
                    (boolean? val) (integer? val))))))

(defn- literal-str-result [ctx inputs]
  (when (and (<= (count inputs) 64) (not-any? :platform inputs))
    (let [choices (mapv #(t/members (:env ctx) (eff ctx %)) inputs)]
      (when (and (<= (reduce *' 1 (map count choices)) 16)
                 (every? literal-str-part? (mapcat identity choices)))
        ;; Preserve UTF-16 bounds when widening an accumulator or return.
        (apply t/union
               (for [parts (bounded-combinations [choices])]
                 (vary-meta (t/lit (apply str (map :val parts))) assoc ::bounded-str true)))))))

(defn- bounded-str-result [ctx inputs result]
  (let [bounds (when (and (= :string (:name result)) (not (length/constrained? result))
                         (not (:guards-disabled? ctx)) (proofs/stable-collection-callable? ctx 'clojure.core/str))
                 (mapv #(stringified-bounds ctx %) inputs))]
    (if (and bounds (every? some? bounds))
      (let [lower (reduce +' 0 (map first bounds))
            upper (when (every? second bounds) (min Integer/MAX_VALUE (reduce +' 0 (map second bounds))))]
        (if (> lower Integer/MAX_VALUE)
          t/never
          (t/with-assumption (or (when (and upper (<= upper 256)) (literal-str-result ctx inputs))
                                 (cond-> (length/with-bounds result lower upper)
                                   (and (= 1 (count inputs))
                                        (not (t/assumption (first inputs)))
                                        (fixed-long-input-bounds (assoc-in ctx [:env :strict-nil] true)
                                                                 (first inputs)))
                                   (assoc :decimal-text :fits-long)))
                             (or (t/assumption result) (some t/assumption inputs)))))
      result)))

(defn- explicit-nil-alternative? [env type]
  (let [members (t/members (dissoc env :strict-nil) type)]
    (and (some #(= :nil (:t %)) members)
         (not-any? #(or (:platform %)
                        (::t/platform-origin (meta %))
                        (#{:unknown :any :rigid :var :ivar :all} (:t %)))
                   members))))

(defmethod special 'str [ctx node _]
  (let [head (first (:children node))
        args (args-of node)
        {:keys [sym type]} (read-var ctx (:val head) head :call)
        inputs (mapv #(infer ctx %) args)]
    (when (and (not (:quiet ctx))
               (#{:off :warning :error} (get-in ctx [:opts :levels 'TSP820-01]))
               (= 'clojure.core/str sym) (= 1 (count args))
               (not-any? :synthetic [node head (first args)])
               (explicit-nil-alternative? (:env ctx) (first inputs)))
      (report! ctx (first args) "TSP820-01"
               (str "str turns nil into an empty string. Argument type is " (show-ref ctx (first inputs)))
               :severity :warning))
    (bounded-str-result ctx inputs (call-fn ctx node (str (:val head)) type args inputs))))

(def ^:private format-conversion
  #"%(?:([1-9][0-9]*+)\$)?([-#+ 0,(<]{0,8}+)([1-9][0-9]*+)?(\.[0-9]++)?([bBhHsScCdoxXeEfgGaA]|[tT][HIklMSLNpzZsQBbhAaCYyjmdeRTrDFc])")

(defn- supported-format-flags? [flags width precision conversion]
  ;; Leave unsupported flag combinations to Formatter. In particular,
  ;; sign flags for hex/octal depend on the argument's numeric class.
  (let [allowed (case (first conversion)
                  \d "-+ 0,(<"
                  (\o \x \X) "-#0<"
                  \f "-#+ 0,(<"
                  (\e \E) "-#+ 0(<"
                  (\g \G) "-+ 0,(<"
                  (\a \A) "-#+ 0<"
                  "-<")]
    (and (= (count flags) (count (set flags)))
         (every? #(str/includes? allowed (str %)) flags)
         (not (and (str/includes? flags "+") (str/includes? flags " ")))
         (not (and (str/includes? flags "-") (str/includes? flags "0")))
         (or width (not (some #{\- \0} flags)))
         (or (nil? precision) (not (str/includes? "cdoxXCtT" (str (first conversion))))))))

(defn- format-template-info [^String template]
  ;; Explicit indices and reuse (%<s) do not advance ordinary numbering.
  ;; Stop at an unsupported conversion instead of guessing its arity.
  (let [matcher (re-matcher format-conversion template)
        end (.length template)]
    (loop [start 0 fixed 0 ordinary 0 last-index 0 required 0 newline? false conversions []]
      (let [index (.indexOf template "%" (int start))]
        (if (neg? index)
          (let [size (+ fixed (- end start))]
            [size (when (and (zero? required) (not newline?)) size) required conversions])
          (when (< (inc index) end)
            (let [size (+ fixed (- index start))]
              (case (.charAt template (inc index))
                \% (recur (+ index 2) (inc size) ordinary last-index required newline? conversions)
                \n (recur (+ index 2) size ordinary last-index required true conversions)
                (when (.lookingAt (.region matcher index end))
                  (let [explicit (.group matcher 1)
                        flags (.group matcher 2)
                        conversion (.group matcher 5)
                        reuse (str/includes? flags "<")
                        position (cond explicit (parse-long explicit) reuse last-index :else (inc ordinary))]
                    (when (and position (<= 1 position Integer/MAX_VALUE)
                               (not (and explicit reuse))
                               (supported-format-flags? flags (.group matcher 3) (.group matcher 4) conversion))
                      (recur (.end matcher) size (if (or explicit reuse) ordinary (inc ordinary))
                             (long position) (max required (long position)) newline?
                             (conj conversions [position conversion])))))))))))))

(defn- invalid-format-value? [input accepted]
  ;; Formatter accepts null for numeric conversions. A generic Clojure
  ;; number need not have a known Java representation.
  (and (not (:platform input)) (not (t/assumption input))
       (case (:t input)
         :lit (and (some? (:val input)) (not (:ambiguous-number-box? input))
                   (not-any? #(instance? % (:val input)) accepted))
         :prim (or (contains? #{:string :keyword :boolean :symbol :uuid} (:name input))
                   (when-let [box (known-number-box input)] (not (contains? accepted box))))
         :class (when (= "java.lang.Character" (:name input))
                  (not (contains? accepted Character)))
         false)))

(defn- check-format-arguments! [ctx sites inputs conversions]
  ;; A repeated argument can fail several conversions. Point to its first failure.
  (loop [[[position conversion] & more] conversions reported #{}]
    (when position
      (let [accepted (case (first conversion)
                      (\d \o \x \X) #{Byte Short Integer Long java.math.BigInteger}
                      (\e \E \f \g \G) #{Float Double java.math.BigDecimal}
                      (\a \A) #{Float Double}
                      (\c \C) #{Byte Short Integer Character}
                      (\t \T) #{Long java.util.Date java.util.Calendar java.time.temporal.TemporalAccessor}
                      nil)
            input (nth inputs position)]
        (if (and accepted (not (reported position)) (invalid-format-value? input accepted))
          (do
            (report! ctx (nth sites position) "TSP2345"
                     (str "format %" conversion " cannot use argument " position " of type " (show-ref ctx input)
                          (when-let [box (known-number-box input)] (str " (" (.getName box) ")"))))
            (recur more (conj reported position)))
          (recur more reported))))))

(defn- checked-format-result [ctx node sites inputs result]
  (let [template (first inputs)
        info (when (and (= :string (:name result)) (not (length/constrained? result))
                        (= :lit (:t template)) (string? (:val template))
                        (not (t/assumption template)) (not (:guards-disabled? ctx))
                        (proofs/stable-collection-callable? ctx 'clojure.core/format))
               (format-template-info (:val template)))]
    (if-let [[lower upper required conversions] info]
      (let [supplied (dec (count inputs))]
        (when-not (::representative-spread? ctx)
          (if (< supplied required)
            (when-not (identical? node (::expected-format-arity ctx))
              (report! ctx node "TSP2554" (str "format template requires at least " required
                                               " value(s), got " supplied)))
            (when-not (identical? node (::expected-format-type ctx))
              (check-format-arguments! ctx sites inputs conversions))))
        (length/with-bounds result lower upper))
      result)))

(defmethod special 'format [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (checked-format-result ctx node (args-of node) inputs result)))

(defmethod special 'subs [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (if (and (= :string (:name result)) (#{2 3} (count inputs))
             (not (some #(or (= t/never %) (t/nilable? (:env ctx) %)) inputs))
             (proofs/stable-collection-callable? ctx 'clojure.core/subs))
      (substring-result ctx node "subs" (rest (args-of node)) inputs result)
      result)))

(doseq [head '[sync dosync]]
  (defmethod special head [ctx node _]
    (let [args (args-of node)]
      (if (and (= 'sync head) (empty? args))
        (do (report! ctx node "TSP2554" "sync expects a flags argument")
            t/unknown)
        (infer-body (thunk-body ctx) (parse/transaction-body head args))))))

(defmethod special 'io! [ctx node _]
  (if (::parse/transaction-expression node)
    t/never
    (infer-body ctx (parse/wrapper-expressions 'io! (args-of node)))))

(def ^:private rounding-modes
  (set (map #(.name ^java.math.RoundingMode %) (java.math.RoundingMode/values))))

(defmethod special 'with-precision [ctx node _]
  (if-let [args (seq (args-of node))]
    (let [{:keys [precision rounding? mode mode-args body]} (parse/precision-parts args)
          type (infer (non-tail ctx) precision)
          expected (if rounding? t/fixed-integer-type (t/union t/fixed-integer-type (t/prim :string)))]
      (assignable! ctx precision type expected)
      (when rounding?
        (cond
          (nil? mode) (report! ctx node "TSP2554" ":rounding expects a rounding mode")
          (= :list (:op mode)) (run! #(infer (non-tail ctx) %) mode-args)
          (not (and (= :sym (:op mode)) (rounding-modes (name (:val mode)))))
          (report! ctx mode "TSP2345" "expected a java.math.RoundingMode constant")))
      (if (= t/never type)
        t/never
        (infer-body (try-boundary ctx) body)))
    (do (report! ctx node "TSP2554" "with-precision expects a precision")
        t/unknown)))

(defmethod special 'with-out-str [ctx node _]
  (let [body (args-of node)
        result (infer-body (non-tail ctx) body)]
    (cond
      (= t/never result) result
      (empty? body) (t/lit "")
      :else (t/prim :string))))

(defmethod special 'with-in-str [ctx node _]
  (if-let [[input & body] (seq (args-of node))]
    (let [type (infer (non-tail ctx) input)
          string-type (t/prim :string)]
      (assignable! ctx input type string-type)
      ;; StringReader is constructed before the body runs.
      (if (or (= t/never type) (disjoint-scalars? (:env ctx) string-type type))
        t/never
        (infer-body (try-boundary ctx) body)))
    (do (report! ctx node "TSP2554" "with-in-str expects an input string")
        t/unknown)))

(defn- check-dynamic-binding! [ctx node target direct?]
  (when (and (= :sym (:op target)) (not (:synthetic target)) (not (:quiet ctx)))
    ;; binding resolves its targets as Vars even if a local has the same name.
    (let [env (:env ctx)
          {:keys [sym]} (resolve-var (assoc ctx :var-reference? true) (:val target) target)
          {:keys [file binding-target-pos]} (env/unique-var-initializer env sym)]
      (when direct? (record-var-use! ctx sym target :var))
      (when (and (not (identical? node (::expected-static-binding ctx)))
                 (not (get-in env [:var-declarations sym :dynamic?]))
                 (or binding-target-pos (false? (core/stdlib-dynamic? sym))))
        (report! ctx target "TSP420-06"
                 (str (case (proofs/builtin-head ctx node)
                        (set! var-set) "Changing a Var with set! or var-set requires a thread binding. "
                        "Thread binding requires a dynamic Var. ")
                      sym " is declared without ^:dynamic")
                 (when binding-target-pos
                   {:related [{:file file :pos binding-target-pos :message "Var declared here"}]}))))))

(defn- check-thread-binding-keys! [ctx node bindings type]
  (when (= :map (:op bindings))
    (doseq [[key] (partition 2 (:children bindings))
            :when (literal-var-reference? ctx key)]
      (check-dynamic-binding! ctx node (last (:children key)) false)))
  (let [env (:env ctx)
        var-type (t/class-type "clojure.lang.Var")]
    (doseq [member (t/members env type)
            :let [keys (case (:t member)
                         :map (apply t/union (map (comp t/lit key) (concat (:req member) (:opt member))))
                         :map-of (:k member)
                         nil)]
            :when (and keys (= :mismatch (:status (t/sub-result env keys var-type))))]
      (assignable! ctx bindings keys var-type))))

(defmethod special 'with-bindings [ctx node _]
  (if-let [[bindings & body] (seq (args-of node))]
    (let [env (:env ctx)
          type (eff ctx (infer ctx bindings))
          expected (t/class-type "clojure.lang.Associative")]
      (when (= :mismatch (:status (t/sub-result env type expected)))
        (assignable! ctx bindings type expected))
      (check-thread-binding-keys! ctx node bindings type)
      (if (= t/never type)
        t/never
        (infer-body (thunk-body ctx) body)))
    (do (report! ctx node "TSP2554" "with-bindings expects a binding map")
        t/unknown)))

(defmethod special 'locking [ctx node _]
  (if-let [[monitor & body] (seq (args-of node))]
    (let [type (infer ctx monitor)
          env (:env ctx)]
      (assignable! ctx monitor type t/some-t)
      (if (= t/never (t/remove-nil env type))
        t/never
        (let [locked (or (first (some-contexts ctx monitor)) ctx)]
          (infer-body (try-boundary locked) body))))
    (do (report! ctx node "TSP2554" "locking expects a monitor")
        t/unknown)))
