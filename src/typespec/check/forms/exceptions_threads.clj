(in-ns 'typespec.check)

(defmethod special 'fn [ctx node _] (infer-fn ctx node nil))
(defmethod special 'fn* [ctx node _] (infer-fn ctx node nil))
(defmethod special 'bound-fn [ctx node _] (infer-fn ctx node nil))

(defmethod special 'memfn [ctx node _]
  (if-let [form (parse/memfn-form node)]
    (infer-fn ctx form nil)
    (do (if (seq (args-of node))
          (report! ctx node "TSP2345" "memfn expects a method name and parameter symbols")
          (report! ctx node "TSP2554" "memfn expects a method name"))
        t/unknown)))

(defn- direct-thrown-values [ctx body]
  (let [[form & more] body
        [operand & extra] (args-of form)]
    (when (and (empty? more) (= 'throw (proofs/builtin-head ctx form)) operand (empty? extra))
      (let [local (plain-local ctx operand)
            type (cond
                   (and (= :nil (:op operand)) (literal-node? operand)) t/nil-t
                   (and local (not (env/tag-node operand))) (get-in ctx [:locals local]))
            env (assoc (:env ctx) :strict-nil true)]
        (when type
          (let [null-exception [NullPointerException (t/class-type "java.lang.NullPointerException")]
                values (mapv (fn [member]
                               (case (:t member)
                                 :nil null-exception
                                 :class (when-let [class (t/load-class (:name member))]
                                          (when (.isAssignableFrom Throwable class) [class member]))
                                 nil))
                             (t/members env type))]
            (when (and (seq values) (every? some? values))
              (cond-> values
                (and (contains? (:hinted ctx) local) (not (::java-non-null (meta type))))
                (conj null-exception)))))))))

(defn- catch-result-types [ctx clauses thrown]
  (let [imports (:imports (:file ctx))]
    (loop [[clause & more] clauses, caught [], remaining thrown, types []]
      (if clause
        (let [[class-name local & body] (args-of clause)
              name (when (= :sym (:op class-name)) (t/resolve-class imports (:val class-name)))
              class (when name (t/load-class name))
              binding? (and (= :sym (:op local)) (simple-symbol? (:val local)))
              throwable? (or (nil? class) (.isAssignableFrom Throwable class))
              shadow (when (and class throwable?)
                       (some (fn [[^Class earlier at]] (when (.isAssignableFrom earlier class) at)) caught))
              _ (cond
                  (or (not= :sym (:op class-name)) (not binding?))
                  (report! ctx (or (when (= :sym (:op class-name)) local) class-name clause)
                           "TSP420-02" "catch expects an exception class and a local symbol")
                  (not throwable?)
                  (report! ctx class-name "TSP420-02" (str name " is not a subclass of Throwable"))
                  (and (nil? class) (:strict (:opts ctx)))
                  (report! ctx class-name "TSP420-03" (str "cannot check catch class " (:val class-name)))
                  (and shadow (#{:warning :error} (get-in ctx [:opts :levels 'TSP420-04])))
                  (report! ctx class-name "TSP420-04" (str name " is already handled by an earlier catch")
                           :severity :warning
                           :related [{:file (:file (:file ctx)) :pos (:pos shadow) :message "earlier catch class"}]))
              candidates (when class
                           (distinct
                            (keep (fn [[^Class exception value]]
                                    (cond
                                      (.isAssignableFrom ^Class class exception) value
                                      (.isAssignableFrom exception class) (t/class-type name)))
                                  remaining)))
              reachable? (and binding? (= :sym (:op class-name)) throwable? (nil? shadow)
                              (or (nil? remaining) (seq candidates) (and (nil? class) (seq remaining))))
              known-catch? (and class reachable? (.isAssignableFrom Throwable class))
              actual (when (and reachable? (seq candidates) (nil? (next candidates))) (first candidates))
              narrowed? (and actual (not= (:name actual) name))
              type (or actual (when name (t/class-type name)) t/unknown)
              body-ctx (if binding?
                         (bind ctx (:val local) (cond-> type narrowed? (vary-meta assoc ::catch-class name))
                               :hinted true :compiler-class name :declaration local)
                         ctx)
              value (infer-body body-ctx body)]
          (recur more
                 (cond-> caught (and class binding? throwable? (nil? shadow)) (conj [class class-name]))
                 (if (and known-catch? (some? remaining))
                   (filterv (fn [[^Class exception]] (not (.isAssignableFrom ^Class class exception))) remaining)
                   remaining)
                 (cond-> types reachable? (conj value))))
        types))))

(defn- test-handles-exception? [ctx catches exception]
  ;; Only the first applicable catch can establish intent. A broad catch
  ;; or a rethrow is not evidence that this specific failure was expected.
  (when (::test-code ctx)
    (loop [[clause & more] catches]
      (when clause
        (let [[class binding & handler] (args-of clause)
              ^Class target (when (= :sym (:op class))
                              (some-> (t/resolve-class (get-in ctx [:file :imports]) (:val class))
                                      t/load-class))]
          (cond
            (= target exception)
            (and (= :sym (:op binding)) (simple-symbol? (:val binding)) (seq handler)
                 (not-any? #(source-contains? (fn [n] (and (= :list (:op n))
                                                           (= 'throw (proofs/builtin-head ctx n)))) %) handler))
            (and target (not (.isAssignableFrom target exception))) (recur more)))))))

(defmethod special 'try [ctx node _]
  (let [ctx (try-boundary ctx)
        [body clauses] (split-with (complement parse/try-clause) (args-of node))
        [catches [cleanup & after]] (split-with #(= 'catch (parse/try-clause %)) clauses)
        finally? (= 'finally (parse/try-clause cleanup))
        _ (when (and cleanup (or (seq after) (not finally?)))
            (if finally?
              (report! ctx cleanup "TSP420-02" "finally must be the last clause of try")
              (report! ctx cleanup "TSP420-02" "only catch or finally may follow catch")))
        tested (when (and (::test-code ctx) (not (next body))) (first body))
        parser-arg (when tested (second (:children tested)))
        parser-failure (when (literal-node? parser-arg)
                         (literal-parser-exception (unary-string-parser ctx tested) parser-arg))
        lookup (when tested (literal-lookup-outcome ctx tested))
        body-ctx (cond-> ctx
                   (and (class? lookup)
                        (or (test-handles-exception? ctx catches lookup)
                            (and (= lookup StringIndexOutOfBoundsException)
                                 (test-handles-exception? ctx catches IndexOutOfBoundsException))))
                   (assoc ::expected-lookup-failure tested)
                   (and parser-failure (test-handles-exception? ctx catches parser-failure))
                   (assoc ::expected-parser-input parser-arg)
                   (test-handles-exception? ctx catches NullPointerException)
                   (assoc ::expected-npe body)
                   (and tested (test-handles-exception? ctx catches java.util.MissingFormatArgumentException))
                   (assoc ::expected-format-arity tested)
                   (and tested (test-handles-exception? ctx catches java.util.IllegalFormatConversionException))
                   (assoc ::expected-format-type tested)
                   (and tested (test-handles-exception? ctx catches IndexOutOfBoundsException))
                   (assoc ::expected-bad-group tested)
                   (and tested (or (test-handles-exception? ctx catches StringIndexOutOfBoundsException)
                                   (test-handles-exception? ctx catches IndexOutOfBoundsException)))
                   (assoc ::expected-subs-bounds tested)
                   (and tested (test-handles-exception? ctx catches ArithmeticException))
                   (assoc ::expected-subs-overflow tested)
                   (and tested (test-handles-exception? ctx catches IllegalArgumentException))
                   (assoc ::expected-bad-replacement tested)
                   (and tested (test-handles-exception? ctx catches IllegalStateException))
                   (assoc ::expected-static-binding tested))
        normal (apply t/union (infer-body body-ctx body)
                      (catch-result-types ctx catches (direct-thrown-values ctx body)))
        cleanup-type (when finally? (infer-body ctx (args-of cleanup)))]
    (doseq [form (cond-> after (and cleanup (not finally?)) (conj cleanup))]
      (case (parse/try-clause form)
        catch (catch-result-types ctx [form] nil)
        finally (infer-body ctx (args-of form))
        (infer ctx form)))
    (if (= t/never cleanup-type) t/never normal)))

(defn- mentions-symbol? [node sym]
  (or (and (= :sym (:op node)) (= sym (:val node)))
      (some #(mentions-symbol? % sym) (:children node))))

(defn- threaded-step [ctx step first? previous display input hinted?]
  (let [locals (:locals ctx)
        sym (if (or (contains? locals '__threaded) (mentions-symbol? step '__threaded))
              (let [step-names (into #{} (keep #(when (= :sym (:op %)) (:val %)))
                                     (tree-seq (comp seq :children) :children step))]
                (first (remove #(or (contains? locals %) (contains? step-names %))
                               (map #(symbol (str "__threaded_" %)) (range)))))
              '__threaded)
        acc {:op :sym :val sym :pos (:pos previous) :synthetic true ::parse/display-form display}
        ;; The synthetic receiver replaces the original expression. A hint
        ;; on that expression must not leak into later steps.
        input-class (when (and (identical? previous display) (env/tag-node previous))
                      (compiler-value-class ctx previous))
        call (threaded-call step first? acc)]
    (infer (cond-> (bind ctx sym input :why (why-of ctx previous input) :hinted hinted? :compiler-class input-class)
             (and *callables* (selected-editor-node? ctx (first (:children call))))
             (assoc ::thread-slot (if first? :first :last)))
           call)))

(defn- threaded-input-form [node initial prefix-size]
  ;; Keep the prefix as syntax. Most steps never need a diagnostic, and
  ;; eagerly rendering every prefix copies a quadratic amount of text.
  (if (= prefix-size 2)
    initial
    {:op :list :children (take prefix-size (:children node))}))

(defn- thread-steps [ctx node first? some?]
  (let [[x & steps] (args-of node) env (:env ctx)
        [tracked present] (::saved-thread ctx)
        proof (when (and some? (identical? tracked node)) present)]
    (loop [ty (infer ctx x) prev x steps steps maybe-nil? false platform? false n 0]
      (if (empty? steps)
        (cond
          maybe-nil? (t/union ty t/nil-t)
          platform? (if (= t/never ty) t/nil-t (indexed ty))
          :else ty)
        ;; A platform read can short-circuit without promoting the result
        ;; to an explicitly nullable type in permissive mode.
        (let [platform? (or platform? (and some? (:platform ty)))
              in (if some? (t/remove-nil env (dissoc ty :platform)) ty)
              maybe-nil? (or maybe-nil? (and some? (t/nilable? env ty)))]
          (if (and some? (never-type? env in))
            (if (or maybe-nil? platform?) t/nil-t t/never)
            (let [step (first steps)
                  display (threaded-input-form node x (+ 2 n))
                  hinted? (if (and (pos? n) (= :sym (:op prev)))
                            (or (env/tag-node prev) (compiler-hinted-var-return? ctx prev))
                            (compiler-knows? ctx prev))
                  out (threaded-step ctx step first? prev display in hinted?)]
              ;; A guard on x excludes only the initial nil path. Never
              ;; discard nil introduced by a later transformation.
              (when (and proof (or (zero? n) @proof))
                (let [strict (assoc env :strict-nil true)]
                  (vreset! proof (and (not= t/never out) (not (t/assumption out))
                                      (every? #(and (not (t/may-be-nil-leaf? %))
                                                    (= :proved (:status (t/sub-result strict % t/some-t))))
                                              (t/members strict out))))))
              (recur out step (rest steps) maybe-nil? platform? (inc n)))))))))

(defn- thread [ctx node first? some?]
  (if (> (count (:children node)) 1)
    (thread-steps ctx node first? some?)
    (do (report! ctx node "TSP2554" (str (:val (first (:children node))) " requires an initial value"))
        t/unknown)))

(defmethod special '-> [ctx node _] (thread ctx node true false))
(defmethod special '->> [ctx node _] (thread ctx node false false))
(defmethod special 'some-> [ctx node _] (thread ctx node true true))
(defmethod special 'some->> [ctx node _] (thread ctx node false true))

(defmethod special 'doseq [ctx node _]
  (let [[bindings & body] (args-of node)]
    (when-let [body-ctx (:ctx (bind-seq-pairs ctx 'doseq bindings))]
      (infer-body body-ctx body))
    t/nil-t))

(defn- lazy-seq-shape [type]
  (case (:t type)
    :coll (assoc type :jvm-class "clojure.lang.LazySeq")
    :union (update type :types #(mapv lazy-seq-shape %))
    type))

(defmethod special 'for [ctx node _]
  (let [[bindings & body] (args-of node)
        ;; A nested consumer such as doall can force the sequence inside the try.
        deferred? (some #(identical? node %) (::expected-npe ctx))]
    (if-let [{body-ctx :ctx :keys [lower upper assumption]} (bind-seq-pairs ctx 'for bindings false deferred?)]
      (t/with-assumption
       (lazy-seq-shape
        (length/with-bounds {:t :coll :kind :seq :of (widen (dissoc (infer-body body-ctx body) :fresh))}
                            lower upper))
       assumption)
      (lazy-seq-shape (length/with-bounds {:t :coll :kind :seq :of t/never} 0 0)))))

(defmethod special 'dotimes [ctx node _]
  (let [[bindings & body] (args-of node)
        [s n :as args] (:children bindings)
        amount (infer ctx n)
        precise? (and (= :vector (:op bindings)) (= 2 (count args)) (= :sym (:op s))
                      (empty? (:directives s)) (not (env/tag-node s))
                      (not (:guards-disabled? ctx))
                      (every? #(proofs/stable-collection-callable? ctx %)
                              '[clojure.core/dotimes clojure.core/when clojure.core/<
                                clojure.core/long clojure.core/unchecked-inc])
                      (not-any? #(and (= :sym (:op %)) (= 'recur (:val %)))
                                (mapcat #(tree-seq (comp seq :children) :children %) body)))
        receiver (when precise? (counted-vector-source ctx n))
        upper (when precise?
                (or (some-> (fixed-long-input-bounds ctx amount) second)
                    (when receiver Integer/MAX_VALUE)))
        index (if (and upper (pos? upper))
                (t/with-assumption (t/fixed-int-range 0 upper) (t/assumption amount))
                (t/prim :int))
        receiver-id (when receiver (get-in ctx [:binding-ids (:val receiver)]))
        bound (bind (cond-> ctx receiver (counted-vector-body receiver)) (:val s) index :declaration s)
        index-id (when receiver-id (get-in bound [:binding-ids (:val s)]))
        analysis (cond-> bound index-id (update ::index-below-count (fnil conj #{}) [receiver-id index-id]))]
    (infer-body analysis body)
    t/nil-t))

(defn- close-receiver-class [ctx member init]
  (or (class-of ctx member)
      (:jvm-class member)
      (case (:t member)
        (:atom :volatile) (t/cell-classes (:t member))
        :map (when (= :map (:op init)) "clojure.lang.APersistentMap")
        :coll (case (:op init)
                :vector "clojure.lang.PersistentVector"
                :set "clojure.lang.PersistentHashSet"
                nil)
        nil)))

(defn- check-close! [ctx binding init actual]
  (let [env (:env ctx)
        hint (when (#{:unknown :any} (:t (t/resolve-t env actual)))
               (env/hint-type (:file ctx) binding))
        members (t/members env (eff ctx (or hint actual)))
        classes (distinct (map #(close-receiver-class ctx % init)
                               (remove #(#{:any :nil :never} (:t %)) members)))]
    (when (some #(= :nil (:t %)) members)
      (report! ctx init "TSP2531" "with-open resource may be nil when close is called"))
    (doseq [cname classes
            :when (and cname (java/has-class? cname))
            :let [methods (java/methods-named cname "close" false)
                  shown (java/short-name cname)]]
      (cond
        (empty? methods)
        (report! ctx init "TSP2339" (str "with-open resource " shown " has no instance method close"))

        (not-any? #(empty? (:params %)) methods)
        (report! ctx init "TSP2554" (str "with-open resource " shown " has no zero-argument close method"))))
    (when (and (:strict (:opts ctx))
               (some #(not (some-> % java/has-class?)) classes))
      (report! ctx init "TSP210-01" "with-open resource close method is not checked"
               :reasons #{:close-method}))))

(defmethod special 'with-open [ctx node _]
  (let [[bindings & body] (args-of node)
        forms (:children bindings)]
    (if (and (= :vector (:op bindings)) (even? (count forms))
             (every? #(= :sym (:op %)) (take-nth 2 forms)))
      (let [reachable? (volatile! true)
            closes? (volatile! true)
            c (bind-pairs ctx bindings
                          (fn [c binding init actual]
                            (when @reachable?
                              (if (= t/never actual)
                                (vreset! reachable? false)
                                (do
                                  (check-close! c binding init actual)
                                  ;; A nil resource fails in finally, after later
                                  ;; initializers and the body have run.
                                  (when (= t/never (t/remove-nil (:env c) actual))
                                    (vreset! closes? false)))))))
            result (infer-body (cond-> c (seq forms) try-boundary) body)]
        (if (and @reachable? @closes?) result t/never))
      (do (report! ctx (or bindings node) "TSP2345" "with-open expects a binding vector of symbol and initializer pairs")
          (when (= :vector (:op bindings))
            (run! #(infer ctx %) (take-nth 2 (rest forms))))
          (infer-body ctx body)))))

(defn- bind-local-vars [ctx pairs]
  ;; The macro creates all the Vars before evaluating any initializer.
  ;; The value inside each Var can change through var-set.
  (let [ty (t/class-type "clojure.lang.Var")]
    (reduce (fn [scope [target]]
              (if (and (= :sym (:op target)) (simple-symbol? (:val target)))
                (do (record! scope target ty)
                    (bind scope (:val target) ty :declaration target :compiler-class "clojure.lang.Var"))
                scope))
            ctx pairs)))

(doseq [h '[binding with-redefs with-local-vars]]
  (defmethod special h [ctx node _]
    (let [[bindings & body] (args-of node)
          _ (when-not (= 'with-redefs h) (check-binding-pairs! ctx node bindings))
          pairs (partition 2 (:children bindings))
          _ (when (= 'binding h)
              (doseq [[target] pairs] (check-dynamic-binding! ctx node target true)))
          scope (if (= 'with-local-vars h) (bind-local-vars ctx pairs) ctx)
          inputs (mapv #(infer (non-tail scope) (second %)) pairs)
          bound (reduce note-binding-stop (dissoc scope ::binding-stop) inputs)
          analysis (if (= 'with-redefs h)
                     (thunk-body (assoc bound :guards-disabled? true))
                     (try-boundary bound))]
      (infer-bound-body analysis body nil))))

(defmethod special 'doto [ctx node _]
  (if-let [[receiver & forms] (seq (args-of node))]
    (let [type (java-receiver-type ctx receiver)
          hinted? (compiler-knows? ctx receiver)
          body-ctx (dissoc ctx :recur-target)]
      (if (or (= t/never type)
              (some #(= t/never (threaded-step body-ctx % true receiver receiver type hinted?)) forms))
        t/never
        type))
    (do (report! ctx node "TSP2554" "doto expects a receiver")
        t/unknown)))

(defmethod special 'as-> [ctx node _]
  (let [[x pattern & forms] (args-of node)]
    (if pattern
      ;; Each step rebinds the same let pattern in the preceding step's scope.
      (loop [scope (dissoc ctx ::binding-stop), init x, steps forms]
        (let [bound (bind-pairs scope {:children [pattern init]})]
          (cond
            (::binding-stop bound) (::binding-stop bound)
            (next steps) (recur bound (first steps) (next steps))
            :else (infer bound (or (first steps) pattern)))))
      (do (report! ctx node "TSP2554" "as-> requires a value and a binding form")
          t/unknown))))

(defn- conditional-step-class [ctx step]
  ;; The accumulator supplies one additional argument to the step.
  (if-let [tag (env/tag-node step)]
    (env/hint-class (:file ctx) tag)
    (let [head (if (= :list (:op step)) (first (:children step)) step)
          argc (if (= :list (:op step)) (count (:children step)) 1)]
      (case (proofs/guard-symbol ctx head)
        (clojure.core/str clojure.core/subs clojure.core/name clojure.core/format) "java.lang.String"
        clojure.core/class "java.lang.Class"
        (compiler-call-return-class ctx head argc)))))

(defn- conditional-thread [ctx node first?]
  (let [[x & clauses] (args-of node)
        source-local (plain-local ctx x)
        initial (infer ctx x)]
    (if (or (nil? x) (odd? (count clauses)))
      (do (report! ctx node "TSP2554" "conditional threading requires a value followed by test/step pairs")
          t/unknown)
      (loop [ty initial, previous x, compiler-class (if (= :str (:op x)) "java.lang.String" (compiler-value-class ctx x))
             pairs (seq (partition 2 clauses)), size 2]
        (if (and pairs (not= t/never ty))
          (let [[[test step] & more] pairs
                [on off] (condition-contexts ctx test)
                ;; Before any step can run, the accumulator still aliases the original local.
                input (fn [branch] (or (when (identical? previous x) (get-in branch [:locals source-local])) ty))
                executed (if on
                           (threaded-step (guarded-group-context on test step) step first? previous
                                          (cond-> (threaded-input-form node x size)
                                            (> size 2) (assoc ::conditional-result true))
                                          (input on)
                                          (if (= size 2) (compiler-knows? ctx x) compiler-class))
                           t/never)
                joined (t/union executed (if off (input off) t/never))]
            ;; Bound the number of shapes produced by independent optional steps.
            (recur (if (> (count (:types joined)) 32) t/unknown joined)
                   (if on step previous)
                   ;; The compiler sees both arms of the generated if, even
                   ;; when flow analysis proves the test always succeeds.
                   (when (and compiler-class (= compiler-class (conditional-step-class ctx step)))
                     compiler-class)
                   (seq more) (+ size 2)))
          ty)))))

(defmethod special 'cond-> [ctx node _] (conditional-thread ctx node true))
(defmethod special 'cond->> [ctx node _] (conditional-thread ctx node false))

;; maps
