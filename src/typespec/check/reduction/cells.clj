(in-ns 'typespec.check)

(defn- initial-cell-content [ty]
  ;; IObj is an implicit interface of reify, independent of its protocols.
  (if (and (= "clojure.lang.IObj" (:name ty)) (seq (:protocols ty)))
    t/unknown
    (case (:t ty)
      :map (if-let [class (get-in ty [:record :class])]
             (t/class-type class)
             (t/prim :map))
      :map-of (dissoc ty :min-count :max-count :fresh)
      :coll (if (and (= :never (:t (:of ty))) (:kind ty))
              (t/prim (:kind ty))
              (dissoc ty :items :prefix-items :seqable-element :min-count :max-count :fresh :entry-map :iterate-seed))
      :union (apply t/union (map initial-cell-content (:types ty)))
      (widen (dissoc ty :fresh :items :min-count :max-count :array-length :exact-array? :java-boxed-class
                     :java-element-class :java-element-nullness :java-element-upper-bound :java-element-value :java-x509-factory? :seqable-element
                     :java-list-elements :java-list-items :java-empty-collection? :java-random-access-list? :java-factory-list? :java-optional
                     :java-write-non-null-args :java-write-argument-types :java-class-target :java-class-array? :java-exception
                     :java-map-classes :java-map-nullness :java-map-covariant-slots :java-map-content
                     :java-entry-fields :java-entry-items :java-element-entry-fields
                     :java-known-args :java-generic-receiver :java-argument-bounds)))))

(defn- cell-contents [ctx node ty kind]
  (let [members (t/members (:env ctx) (eff ctx ty))
        allowed? (if kind #{kind} t/cell-classes)
        cells (filter #(allowed? (:t %)) members)]
    (when (and (seq cells) (every? #(or (= :nil (:t %)) (allowed? (:t %))) members))
      (when (some #(= :nil (:t %)) members)
        (let [[class-name & other-classes] (distinct (map (comp t/cell-classes :t) cells))
              expected (t/class-type (if (seq other-classes) "clojure.lang.IDeref" class-name))]
          (assignable! ctx node ty expected)))
      (mapv :of cells))))

(defn- cell-write! [ctx node actual content kind]
  (binding [t/*strict-shapes* true]
    (let [resolved (t/resolve-t (:env ctx) content)]
      (if (= :unknown (:t resolved))
        (let [origin (t/unknown-source resolved)]
          (unchecked-hof! ctx node (str (name kind) " content type is not checked")
                          (if (= :volatile kind) :volatile-content :atom-content)
                          (when (= :untyped-atom-content (:reason origin)) origin)))
        (assignable! ctx node actual content)))))

(defn- typed-cell [ctx node kind actual expected]
  (if (= t/never actual)
    t/never
    (let [nil-seed? (= t/nil-t actual)
          content (cond
                    expected expected
                    (not nil-seed?) (initial-cell-content actual)
                    (= :atom kind) (unknown-at ctx node t/unknown :untyped-atom-content nil)
                    :else t/unknown)]
      (cond-> {:t kind :of content}
        nil-seed? (vary-meta assoc ::cell-initial-nil true)))))

(defn- check-validator [ctx site validator initial message]
  (let [env (:env ctx)
        active (truth-part env validator true)]
    (when-not (= t/never active)
      (let [result (if (::contextual-operation (meta validator))
                     (apply-fn-node ctx site [initial] true)
                     (invoke-spread-callback ctx site active [initial]))
            split (when-not (:synthetic site) (filter-splitter ctx site))]
        (when (and (= t/never (truth-part env validator false))
                   (not (or (t/assumption initial) (:platform initial) (t/assumption validator))))
          (cond
            (= t/never result) t/never
            (or (= t/never (truth-part env result true))
                (and split (= t/never (first (split initial)))))
            (do (report! ctx site "TSP2345" (str message (t/show initial)))
                t/never)))))))

(defn- atom-result [ctx node sites inputs content]
  (let [initial (first inputs)]
    (cond
      (some #{t/never} inputs) t/never
      (even? (count inputs))
      (do (report! ctx node "TSP2554" "atom expects key/value options after its initializer")
          t/unknown)
      :else
      (do
        (when-let [i (atom-option-index inputs :meta)]
          (let [metadata (truth-part (:env ctx) (nth inputs i) true)]
            (when-not (= t/never metadata)
              (assignable! ctx (nth sites i) metadata metadata-type))))
        (or (when-let [i (atom-option-index inputs :validator)]
              (check-validator ctx (nth sites i) (nth inputs i) initial
                               "atom validator rejects initial value "))
            (typed-cell ctx node :atom initial content))))))

(defmethod special 'atom [ctx node _]
  (let [[init & options :as args] (args-of node)
        content (:cell-content ctx)
        ctx (dissoc ctx :cell-content)]
    (if init
      (let [ty (infer-with-expected ctx init content)
            validator (get args (atom-option-index args :validator))
            inputs (into [ty] (map #(if (and (identical? validator %) (callback-node? ctx %))
                                      contextual-operation-type
                                      (infer ctx %))) options)]
        (when content (cell-write! ctx init ty content :atom))
        (atom-result ctx node args inputs content))
      (do (report! ctx node "TSP2554" "atom expects an initializer") t/unknown))))

(defmethod special 'volatile! [ctx node _]
  (let [[init & extra] (args-of node)
        content (:cell-content ctx)
        ctx (dissoc ctx :cell-content)]
    (if (and init (empty? extra))
      (let [type (infer-with-expected ctx init content)]
        (cond
          (= t/never type) t/never
          content (do (cell-write! ctx init type content :volatile)
                      (typed-cell ctx node :volatile type content))
          (and (identical? node (::local-builder-init ctx)) (::transient-kind type))
          (typed-cell ctx node :volatile type type)
          :else (unknown-at ctx node (t/class-type (t/cell-classes :volatile)) :untyped-volatile-content nil)))
      (second (core-call-result ctx node)))))

(defmethod special 'var-set [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (if (and (= 2 (count inputs)) (not= t/never result))
      (let [target (first (args-of node))]
        (when (literal-var-reference? ctx target)
          (check-dynamic-binding! ctx node (last (:children target)) false))
        (peek inputs))
      result)))

(defmethod special 'vreset! [ctx node _]
  (let [[[reference value :as inputs] result] (core-call-result ctx node)
        [target update-node] (args-of node)]
    (if (and (= 2 (count inputs)) (not= t/never result))
      (do (doseq [content (distinct (cell-contents (assoc ctx :quiet true) target reference :volatile))]
            (cell-write! ctx update-node value content :volatile))
          value)
      result)))

(defmethod special 'remove-watch [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    (if (and (= 2 (count inputs)) (not= t/never result))
      (first inputs)
      result)))

(defn- check-deref-target! [ctx site target type members timed?]
  (let [^Class reference (if timed? clojure.lang.IBlockingDeref clojure.lang.IDeref)
        future java.util.concurrent.Future
        expected (t/union (t/class-type (.getName reference)) (t/class-type (.getName future)))
        literal-collection? (and (#{:vector :map :set} (:op target))
                                 (empty? (:directives target))
                                 (not (env/tag-node target)))
        invalid (some (fn [member]
                        (when (or literal-collection?
                                  (and timed? (t/cell-classes (:t member)))
                                  (and (:exact-reify? member)
                                       (= :mismatch (:status (t/sub-result (:env ctx) member expected))))
                                  (when-let [^Class cls (known-object-class ctx nil member)]
                                    (and (not (.isAssignableFrom reference cls))
                                         (not (.isAssignableFrom future cls)))))
                          member))
                      members)]
    (when invalid
      (assignable! ctx site (if (= :nil (:t invalid)) type invalid) expected))))

(defn- deref-result [ctx node target ty options inferred-options]
  (let [site (or target node)
        contents (when ty (cell-contents ctx site ty nil))
        members (when (and ty (not (seq contents))) (t/members (:env ctx) (eff ctx ty)))
        reduced? (and (seq members) (every? reduced-type? members))
        delayed-results (map #(or (:future-result %) (:delay-result %)) members)
        delay? (some #(= "clojure.lang.Delay" (:name %)) members)
        option-types (or inferred-options (mapv #(infer ctx %) options))
        arity (if (or target ty) (inc (count option-types)) 0)]
    (cond
      (some #{t/never} (cons ty option-types)) t/never
      (and (seq contents) (empty? option-types))
      (if (and (cell-constructors (proofs/builtin-head ctx target)) (::cell-initial-nil (meta ty)))
        t/nil-t
        (apply t/union contents))
      (and reduced? (empty? option-types))
      (t/with-assumption (apply t/union (map reduced-payload members)) (t/assumption ty))
      (or (not (#{1 3} arity)) (seq contents) reduced? (and delay? (seq option-types)))
      (do (report! ctx node "TSP2554" (cond (seq contents) (if (= :atom (:t ty))
                                                           "deref of an atom expects one argument"
                                                           "deref of a mutable cell expects one argument")
                                           reduced? "deref of Reduced expects one argument"
                                           delay? "deref of Delay expects one argument"
                                           :else "deref expects 1 or 3 arguments"))
          t/unknown)
      :else
      (do
        (check-deref-target! ctx site target ty members (boolean (seq option-types)))
        (when (seq option-types)
          (let [actual (eff ctx (first option-types))
                expected (t/prim :number)]
            (when (= :mismatch (:status (t/sub-result (:env ctx) actual expected)))
              (assignable! ctx (or (first options) node) actual expected))))
        (if (seq option-types)
          (if (and (seq delayed-results) (every? some? delayed-results))
            (t/with-assumption (apply t/union (concat delayed-results (rest option-types))) (t/assumption ty))
            t/unknown)
          (refine-unary-result ctx ty t/unknown
                               #(or (:future-result %)
                                    (when-not (:guards-disabled? ctx) (:delay-result %))
                                    (referenced-var-value ctx node % t/unknown)
                                    (when (t/unknown-source %) (located-unknown-result %)))))))))

(defmethod special 'deref [ctx node _]
  (let [[target & options] (args-of node)]
    (deref-result ctx node target (when target (infer ctx target)) options nil)))

(defn- atom-write-contents [ctx target ty values?]
  (or (cell-contents ctx target ty :atom)
      (let [expected (t/class-type (if values? "clojure.lang.IAtom2" "clojure.lang.IAtom"))]
        (when (= :mismatch (:status (t/sub-result (:env ctx) (eff ctx ty) expected)))
          (assignable! ctx target ty expected))
        nil)))

(defn- atom-value-pairs [contents after]
  (apply t/union (for [before (or (seq contents) [t/unknown])]
                   (t/tuple [before (or after before)]))))

(defn- reset-result [ctx node op args types]
  (let [compare? (= 'compare-and-set! op)
        values? (= 'reset-vals! op)
        arity (if compare? 3 2)]
    (cond
      (not= arity (count args))
      (do (report! ctx node "TSP2554" (str op " expects " arity " arguments")) t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [contents (atom-write-contents ctx (first args) (first types) values?)
            actual (peek types)]
        ;; The old value in compare-and-set! is an identity test. Only the new value is written.
        (doseq [content (distinct contents)] (cell-write! ctx (last args) actual content :atom))
        (cond compare? (t/prim :boolean)
              values? (atom-value-pairs contents (dissoc actual :fresh))
              (and (seq contents)
                   (every? #(= :unknown (:t (t/resolve-t (:env ctx) %))) contents))
              (dissoc actual :fresh)
              (seq contents) (apply t/union contents)
              :else t/unknown)))))

(doseq [op '[reset! reset-vals! compare-and-set!]]
  (defmethod special op [ctx node _]
    (let [args (args-of node)]
      (reset-result ctx node op args (mapv #(infer ctx %) args)))))

(defn- swap-result [ctx node op sites inputs]
  (let [[target f & args :as all] sites
        values? (= 'swap-vals! op)]
    (if-not f
      (do (run! #(infer ctx %) all)
          (report! ctx node "TSP2554" (str op " expects an atom and an update function"))
          t/unknown)
      (let [ty (if inputs (first inputs) (infer ctx target))
            contents (atom-write-contents ctx target ty values?)
            arg-types (if inputs (subvec inputs 2) (mapv #(infer ctx %) args))]
        (if (seq contents)
          (let [current (apply t/union contents)
                before (count @*diags*)
                assoc? (= 'assoc (proofs/builtin-head ctx {:op :list :children [f]}))
                result (if assoc?
                         (if (and (seq args) (even? (count args)))
                           (let [accepted (t/union (t/prim :map) (t/prim :vector) t/nil-t)]
                             (assignable! ctx f current accepted)
                             (assoc-entries ctx current (map vector (partition 2 args) (partition 2 arg-types))))
                           (do (report! ctx f "TSP2554" (str "assoc in " op " expects key/value arguments")) t/never))
                         (apply-fn-node ctx f (into [current] arg-types) true))]
            (if (or (= t/never result) (some #{t/never} arg-types))
              t/never
              (do (when (or (not= :unknown (:t result)) (= before (count @*diags*)))
                    (let [write-ctx (cond-> ctx
                                      (and (= :vector (:op (first args)))
                                           (= 'clojure.core/assoc-in (proofs/guard-symbol ctx f)))
                                      (assoc ::atom-assoc-path (first args)))]
                      (doseq [content (distinct contents)] (cell-write! write-ctx f result content :atom))))
                  (if values? (atom-value-pairs contents nil) current))))
          (do (infer ctx f)
              (cond (or (= t/never ty) (some #{t/never} arg-types)) t/never
                    values? (atom-value-pairs nil nil)
                    :else t/unknown)))))))

(doseq [op '[swap! swap-vals!]]
  (defmethod special op [ctx node _]
    (swap-result ctx node op (args-of node) nil)))

(defn- atom-operation [ctx node op sites inputs]
  (cond
    (some #{t/never} inputs) t/never
    (= 'atom op) (atom-result ctx node sites inputs nil)
    (= 'set-validator! op)
    (let [[reference validator] inputs
          contents (cell-contents ctx (first sites) reference :atom)
          current (if (seq contents) (apply t/union contents) t/unknown)]
      (or (check-validator ctx (second sites) validator current
                           "set-validator! rejects current content of type ")
          t/nil-t))
    (and (#{'swap! 'swap-vals!} op) (::contextual-operation (meta (second inputs))))
    (swap-result ctx node op sites inputs)
    (#{'swap! 'swap-vals!} op)
    (let [callback (second inputs)
          site (second sites)
          local (gensym "update")
          assoc? (and (= callback (get builtins/collection-callable-types 'clojure.core/assoc))
                      (proofs/stable-collection-callable? ctx 'clojure.core/assoc))
          f {:op :sym :val (if assoc? 'clojure.core/assoc local)
             :pos (:pos site) :synthetic true
             ::parse/display-form (if (= :sym (:op site)) site {:op :sym :val 'update-fn})}]
      (swap-result (if assoc? ctx (bind ctx local callback)) node op (assoc sites 1 f) inputs))
    :else (reset-result ctx node op sites inputs)))

(defmethod special 'new [ctx node _]
  (let [[cls & args] (args-of node)]
    (constructor-call ctx node
                      (when (= :sym (:op cls)) (t/resolve-class (:imports (:file ctx)) (:val cls)))
                      args)))
