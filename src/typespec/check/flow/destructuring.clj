(in-ns 'typespec.check)

;; ---- destructuring ----

(defn- bounded-combinations [paths]
  (let [variants (fn [steps]
                   (reduce (fn [prefixes choices]
                             (for [prefix prefixes, choice choices] (conj prefix choice)))
                           [[]] steps))
        result (vec (take (inc map-path-budget) (mapcat variants paths)))]
    (when (<= (count result) map-path-budget) result)))

(defn- keys-directive [node]
  (when (= :kw (:op node))
    (let [key (:val node)
          nsp (namespace key)]
      (case (name key)
        ("keys" "keys!") {:key-of #(keyword (or nsp (namespace %)) (name %))
                          :bang? (= "keys!" (name key))}
        "strs" (when-not nsp {:key-of #(when (simple-symbol? %) (name %))})
        "syms" {:key-of #(when (symbol? %) (symbol (or nsp (namespace %)) (name %)))}
        nil))))

(defn- has-bang? [pattern]
  (and (= :map (:op pattern))
       (nil? (env/attr-get pattern :missing))
       (some (fn [[k _]] (or (= :req! (:val k)) (:bang? (keys-directive k)) (has-bang? k)))
             (partition 2 (:children pattern)))))

(defn- map-binding-key [node]
  (case (:op node)
    :sym (:val node)
    :kw (when-not (or (:bang? (keys-directive node))
                      (#{:missing :select :excess :all :strs! :syms!} (:val node)))
          (:val node))
    (:map :vector)
    (when (every? #(#{:sym :kw :str :num :bool :char :nil :list :vector :map :set :quote :var} (:op %))
                  (tree-seq :children :children node))
      (parse/node->data node))
    nil))

(defn- map-binding-order [pairs]
  (let [binding-keys (mapv (comp map-binding-key first) pairs)]
    (if (every? some? binding-keys)
      ;; Clojure expands the directives into a map before binding any fields.
      ;; Assoc can overwrite an explicit binding or promote the array map.
      (let [entries (into {} (map vector binding-keys pairs))
            directives (into {}
                             (keep (fn [[name [node selectors]]]
                                     (when (= :vector (:op selectors))
                                       (when-let [directive (keys-directive node)]
                                         [name [directive selectors]]))))
                             entries)]
        (vals (reduce (fn [bindings [name [{:keys [key-of]} selectors]]]
                        (reduce (fn [bindings node]
                                  (let [local (:val node)]
                                    (if-let [key (and (#{:sym :kw} (:op node)) (key-of local))]
                                      (let [binding (or (first (get bindings local)) node)]
                                        (assoc bindings local [binding node key]))
                                      bindings)))
                                (dissoc bindings name) (:children selectors)))
                      (dissoc entries :as :or) directives)))
      (sort-by (fn [[k _]] (if (keys-directive k) 1 0)) pairs))))

(defn- note-binding-stop [ctx ty]
  (if (and (= :never (:t ty)) (nil? (::binding-stop ctx)))
    (assoc ctx ::binding-stop ty)
    ctx))

(defn- destructuring-key-info [ctx ty key node]
  (let [env (:env ctx)]
    (if (some #(or (= :seq (:kind %))
                   (and (not= :nil (:t %)) (guards/scalar-without-keys? %))
                   (#{:indexed :set :fallback} (get-source-kind env %)))
              (t/members env ty))
      (literal-path-step ctx ty node key)
      (key-info ctx ty key node))))

(defn- bind-map-entry [ctx pattern node key ty outer-why projection defaults & [selected]]
  (let [env (:env ctx)
        {:keys [type optional? declared? status]} (or selected (destructuring-key-info ctx ty key node))
        local (when (= :sym (:op pattern)) (:val pattern))
        default (or (get defaults local) (when (= :alpha11 (destructuring/dialect (get-in ctx [:opts :clojure])))
                                          (get defaults key)))
        default-type (when default (or (::default-type default) (infer ctx default)))
        bang? (and (not (::inherited-missing? ctx)) (has-bang? pattern))
        tname (when (and declared? (or optional? bang?)) (t/show (t/remove-nil env ty)))
        reason (when (and default (not bang?))
                 (cond
                   (and optional? (t/nilable? env default-type)) :nullable-default
                   (t/nilable? env type) :stored-nil))
        bound (cond bang? (t/remove-nil env type)
                    optional? (if default-type (t/union type default-type)
                                  (optional-field-value ty key type t/nil-t))
                    :else type)
        why (cond
              (= :nullable-default reason)
              (str "the :or default for " key " can be nil when the key is absent")
              default (when (= :stored-nil reason)
                        (str key " is " (t/show (t/resolve-t env type))
                             ", and :or applies only when the key is absent"))
              optional? (cond
                          (= :req status) (or outer-why "the destructured value may be nil")
                          declared? (str key " is optional in " tname)
                          :else (str key " may be absent")))]
    (when (and bang? declared? (or optional? (t/nilable? env type)))
      (report! ctx node "TSP2741" (str ":keys! below requires " key ", but it is optional in " tname)))
    ;; Keep the source location for diagnostics. A default can change the
    ;; value, so its truth must never refine the corresponding map entry.
    (let [result (bind-pattern (note-binding-stop ctx default-type)
                               (cond-> pattern
                                 (and local default projection) (assoc ::diagnostic-path (:path projection)))
                               (cond-> bound reason (vary-meta assoc ::t/nil-reason reason))
                               why
                               (when-not (or default bang?) projection))]
      ;; Repeating a computed default could duplicate effects or capture a different binding.
      (if (and local (= :stored-nil reason) (literal-node? default)
               (some? (:val default)) (get-in result [:binding-ids local]))
        (assoc-in result [::literal-defaults (get-in result [:binding-ids local])] default)
        result))))

(defn- finite-map-keys
  ([env ty] (finite-map-keys env ty selector-literal-key))
  ([env ty select-key]
   (let [members (mapcat expand-boolean (t/members env ty))
         keys (mapv select-key (take (inc map-path-budget) members))]
     (when (and (<= 1 (count keys) map-path-budget) (every? some? keys)) keys))))

(defn- finite-lookup-keys [env type]
  (some->> (finite-map-keys env type lookup-key-choice) (mapv first)))

(defn- select-map-entries [ctx source selector selector-type keys]
  (let [entries (mapv #(destructuring-key-info ctx source % selector) (distinct keys))
        declared? (every? :declared? entries)]
    {:type (t/with-assumption (apply t/union (map :type entries))
                              (or (t/assumption source) (t/assumption selector-type)))
     :declared? declared?
     :optional? (or (not declared?) (some :optional? entries))
     :status (when (every? #(= :req (:status %)) entries) :req)}))

(defn- bind-map-selector [ctx pattern selector source why project defaults]
  (if-let [key (static-map-key selector)]
    (bind-map-entry ctx pattern selector key source why (project key) defaults)
    (let [selector-type (eff ctx (infer ctx selector))
          ctx (note-binding-stop ctx selector-type)
          keys (mapv map-lookup-key (mapcat expand-boolean (t/members (:env ctx) selector-type)))
          key (first keys)]
      (if (and (some? key) (= 1 (count keys)))
        (bind-map-entry ctx pattern selector key source why (when-not (integer? key) (project key)) defaults)
        (let [selected (if (and (seq keys) (every? some? keys))
                         (select-map-entries ctx source selector selector-type keys)
                         {:type (or (java-map-value-type (t/remove-nil (:env ctx) source))
                                    (read-map-of ctx source selector-type t/never))
                          :optional? true})]
          (bind-map-entry ctx pattern selector (str "value selected by " (parse/unparse selector))
                          source why nil defaults selected))))))

(defn- append-destructuring-map [ctx shape tail]
  ;; Only an unmodified entry sequence in the tail acts like its source map.
  (let [tail (or (:entry-map tail) tail)]
    (case (:t tail)
      :nil shape
      :lit (if (= "" (:val tail)) shape (t/prim :map))
      :coll (let [[key value] (:items tail)]
              (if-let [k (when (and (= :vector (:kind tail)) (= 2 (count (:items tail))))
                           (selector-literal-key (t/resolve-t (:env ctx) key)))]
                (t/assoc-map-field shape k value)
                (t/prim :map)))
      :map (let [index (:map-index tail)
                 unspecified (fn [k]
                               (cond index (or (t/map-of-entry (:env ctx) index k) t/never)
                                     (:complete-keys? tail) t/never
                                     :else t/unknown))
                 required (reduce-kv (fn [required k value]
                                       (if (contains? required k)
                                         required
                                         (let [override (or (get (:opt tail) k) (unspecified k))]
                                           (assoc required k (t/union value override)))))
                                     (:req tail) (:req shape))]
             (cond-> (assoc shape :req required
                                  :opt (apply dissoc (:opt tail) (keys required))
                                  :complete-keys? (boolean (:complete-keys? tail)))
               index (assoc :map-index index)))
      :map-of (let [env (:env ctx)
                    keys (mapv selector-literal-key (t/members env (:k tail)))]
                (if (and (<= (count keys) map-path-budget) (every? some? keys))
                  (recur ctx shape (assoc empty-map-shape :opt (zipmap keys (repeat (:v tail)))))
                  (recur ctx shape (indexed-map-shape tail))))
      (t/prim :map))))

(defn- invalid-destructuring-tail? [member]
  (case (:t member)
    :lit (let [value (:val member)]
           (or (number? value) (boolean? value) (keyword? value) (symbol? value)
               (and (string? value) (seq value))))
    :prim (#{:int :double :boolean :keyword :symbol} (:name member))
    :coll (when (= :vector (:kind member))
            (let [[lower upper] (length/bounds member)]
              (or (> lower 2) (and upper (< upper 2)))))
    false))

(defn- invalid-destructuring-entry? [member]
  (and (not (:map-entry? member))
       (case (:t member)
         :nil true
         :lit true
         :prim (#{:int :double :boolean :keyword :symbol :string} (:name member))
         false)))

(defn- destructuring-entry-sequence-members [ctx pattern items]
  (let [members (mapv #(t/members (:env ctx) %) items)
        choices (mapv #(remove invalid-destructuring-entry? %) members)]
    (when-let [[index bad] (first (for [[index types] (map-indexed vector members)
                                       type types
                                       :when (invalid-destructuring-entry? type)]
                                   [index type]))]
      (let [entry (str "map destructuring tail entry at index " index)]
        (if (= :nil (:t bad))
          (report! ctx pattern "TSP2531" (str entry " may be nil"))
          (report! ctx pattern "TSP2345" (str entry " must be a Map.Entry, got " (t/show bad))))))
    (cond
      (some empty? choices) []
      (every? :map-entry? (mapcat identity choices))
      (if-let [variants (bounded-combinations [choices])]
        (mapv (fn [entries]
                (reduce (fn [shape entry]
                          (let [next-shape (append-destructuring-map ctx shape entry)]
                            (if (= :map (:t next-shape)) next-shape (reduced next-shape))))
                        empty-map-shape entries))
              variants)
        [(t/prim :map)])
      :else [(t/prim :map)])))

(defn- destructuring-tail-members [ctx pattern type]
  (let [members (t/members (:env ctx) type)]
    (when-let [bad (some #(when (invalid-destructuring-tail? %) %) members)]
      (report! ctx pattern "TSP2345"
               (if (= :vector (:kind bad))
                 (str "map destructuring tail expects a two-element vector, got length " (length/describe bad))
                 (str "map destructuring cannot append " (t/show bad) " as map entries"))))
    (mapcat (fn [{:keys [kind items] :as member}]
              (cond
                (and (= :seq kind) (= 0 (second (length/bounds member)))) [empty-map-shape]
                (and (= :seq kind) items) (destructuring-entry-sequence-members ctx pattern items)
                :else [member]))
            (remove invalid-destructuring-tail? members))))

(defn- destructuring-map-from-elements [ctx pattern member]
  (let [env (:env ctx)
        element (:of member)
        members (when element (t/members env element))
        [lower upper] (length/bounds member)]
    (if (and (seq members)
             (or (and (= lower upper) (even? lower))
                 (and (not (t/nilable? (assoc env :strict-nil true) element))
                      (every? invalid-destructuring-tail? members))))
      (if (and (= lower upper) (odd? lower))
        (do (report! ctx pattern "TSP2345"
                     (str "map destructuring cannot append " (t/show element)
                          " after an odd number of sequence items"))
            t/never)
        (length/with-bounds {:t :map-of :k element :v element}
                            (if (<= 2 lower) 1 0) (some-> upper (quot 2))))
      (t/prim :map))))

(defn- destructuring-sequence-map [ctx pattern member]
  (let [env (:env ctx)
        items (:items member)
        [lower upper] (length/bounds member)
        count-items (count items)]
    (cond
      (= 0 upper) empty-map-shape

      (= 1 count-items) (first items)

      (nil? items)
      (if (> lower 1)
        (destructuring-map-from-elements ctx pattern member)
        (cond-> (or (:of member) t/unknown)
          (zero? lower) (t/union empty-map-shape)
          (not= 1 upper) (t/union (destructuring-map-from-elements ctx pattern (assoc member :min-count 2)))))

      :else
      (let [pairs (partition 2 items)
            key-choices (mapv (fn [[key-type]] (mapv selector-literal-key (t/members env key-type))) pairs)
            values (mapv second pairs)
            tail? (odd? count-items)
            tails (when tail? (destructuring-tail-members ctx pattern (peek items)))
            steps (cond-> key-choices tail? (conj tails))]
        (if (and tail? (empty? tails))
          t/never
          (if-let [variants (when (every? #(and (seq %) (every? some? %)) key-choices)
                              (bounded-combinations [steps]))]
            (apply t/union
                   (for [variant variants
                         :let [keys (if tail? (pop variant) variant)
                               shape (assoc empty-map-shape :req (into (array-map) (map vector keys values)))]]
                     (if tail? (append-destructuring-map ctx shape (peek variant)) shape)))
            (t/prim :map)))))))

(defn- destructuring-map-input [ctx pattern ty]
  (let [members (t/members (:env ctx) ty)
        seq-type? #(or (= :seq (:kind %)) (and (= :prim (:t %)) (= :seq (:name %))))]
    (if (some seq-type? members)
      (t/with-assumption
       (apply t/union (map #(if (seq-type? %) (destructuring-sequence-map ctx pattern %) %) members))
       (t/assumption ty))
      ty)))

(defn- bind-required-key [ctx binding node key type missing]
  (let [{value-type :type :keys [optional? declared?]} (key-info ctx type key node)
        nonnil? (not-any? t/may-be-nil-leaf? (t/members (assoc (:env ctx) :strict-nil true) value-type))
        ctx (if binding
              (bind-pattern ctx binding (if missing (t/union value-type t/nil-t) value-type)
                            (when missing
                              (if (and nonnil? (symbol? missing)) (str key " is missing when " missing " is not nil")
                                  (str key " can be present with nil or absent"))))
              ctx)
        local (when (= :sym (:op binding)) (:val binding))]
    (when (and (nil? missing) optional? declared?)
      (report! ctx node "TSP2741" (str ":keys! requires " key ", but it is optional in "
                                        (t/show (t/remove-nil (:env ctx) type)))))
    (if (and (symbol? missing) local nonnil?)
      (assoc-in ctx [:missing-of missing local] (get-in ctx [:binding-ids local]))
      ctx)))

(defn- legacy-destructure-map [ctx pattern ty outer-why projection]
  (let [source (destructuring-map-input ctx pattern ty)
        _ (when *key-sources* (capture-key-source! ctx source pattern))
        ;; A sequence and the map constructed from it have different identities.
        projection (when (= source ty) projection)
        ty source
        pairs (partition 2 (:children pattern))
        special (into {} (for [[k v] pairs :when (and (= :kw (:op k)) (nil? (namespace (:val k))))] [(:val k) v]))
        defaults (into {} (for [[k v] (partition 2 (:children (:or special)))] [(:val k) v]))
        missing-node (:missing special)
        missing-sym (:val missing-node)
        ;; Destructuring evaluates its input once. Its whole value and plain
        ;; field bindings share this identity, even without :as.
        [ctx origin path] (track-path ctx (or projection {:path [] :type ty}))
        ctx (cond-> ctx missing-sym (bind missing-sym (t/union (t/prim :map) t/nil-t) :declaration missing-node))
        ctx (if-let [alias (:as special)]
              (bind-pattern ctx alias ty nil {:origin origin :path path})
              ctx)
        project (fn [key] {:origin origin :path (conj path key)})
        ctx (reduce
             (fn [ctx [k v key]]
               (let [kd (keys-directive k)
                     binding (if (#{:sym :kw} (:op k)) (assoc k :op :sym :val (symbol (name (:val k)))) k)]
                 (cond
                   key
                   (bind-map-entry ctx binding v key ty outer-why (project key) defaults)

                   (and kd (= :vector (:op v)))
                   (reduce
                    (fn [ctx s]
                      (if-let [key (when (#{:sym :kw} (:op s)) ((:key-of kd) (:val s)))]
                        (let [sym (symbol (name (:val s)))
                              binding (assoc s :op :sym :val sym)]
                          (if (:bang? kd)
                              (bind-required-key ctx binding s key ty missing-sym)
                            (bind-map-entry ctx binding s key ty outer-why (project key) defaults)))
                        ctx))
                    ctx (:children v))

                   (and (= :kw (:op k)) (#{:as :or :missing} (:val k))) ctx
                   (and (= :kw (:op k)) (#{:select :excess :all} (:val k))) (bind ctx (:val v) t/unknown :declaration v)
                   (and (= :kw (:op k)) (#{:strs! :syms!} (:val k)))
                   (reduce #(bind %1 (:val %2) t/unknown :declaration %2) ctx (filter #(= :sym (:op %)) (:children v)))

                   :else
                   (bind-map-selector ctx binding v ty outer-why project defaults))))
             ctx (map-binding-order pairs))]
    ctx))

(defn- absent-keys-type [ctx source keys]
  (apply t/union
         (for [member (t/members (:env ctx) source)
               :when (not= :never (:t member))
               :let [shape (reduce (fn [shape k]
                                     (case (:status (lookup-key ctx member k))
                                       :req shape
                                       (:nil :absent) (assoc-in shape [:req k] t/nil-t)
                                       (assoc-in shape [:opt k] t/nil-t)))
                                   empty-map-shape keys)]]
           (cond (seq (:req shape)) shape
                 (seq (:opt shape)) (t/union shape t/nil-t)
                 :else t/nil-t))))

(defn- alpha-alias-types [ctx pattern source fields defaults]
  (let [selected (mapv (fn [{[key] :literal}] [pattern (t/lit key)]) fields)
        defaults-shape (assoc empty-map-shape :req defaults)
        map-with-defaults (fn [member]
                            (cond
                              (empty? defaults) member
                              (= t/nil-t member) defaults-shape
                              (= :map (:t member)) (merge-map-shapes (:env ctx) defaults-shape member)
                              :else t/unknown))
        members (t/members (:env ctx) source)]
    {:all (apply t/union (map map-with-defaults members))
     :select (apply t/union
                    (for [source (map map-with-defaults members)]
                      (if (#{:nil :never :unknown} (:t source)) source
                          (project-map-keys (assoc ctx :quiet true) source selected))))
     :excess (apply t/union
                    (for [member members
                          :let [remaining (dissoc-map-keys member (map (comp first :literal) fields) true)]]
                      (if (#{:nil :never} (:t remaining))
                        remaining
                        (let [[lower upper] (length/bounds (t/map-length remaining))]
                          (cond (= 0 upper) t/nil-t
                                (pos? lower) remaining
                                :else (t/union remaining t/nil-t))))))}))

(defn- alpha-destructure-map [ctx pattern input outer-why projection]
  (let [source (destructuring-map-input ctx pattern input)
        _ (when *key-sources* (capture-key-source! ctx source pattern))
        fields (destructuring/alpha-bindings pattern)
        missing-node (env/attr-get pattern :missing)
        missing (:val missing-node)
        handles-missing (or missing (::inherited-missing? ctx))
        ctx (dissoc ctx ::inherited-missing?)
        summaries (into {} (keep (fn [key] (when-let [node (env/attr-get pattern key)] [key node]))) [:select :excess :all])
        flat? (every? #(and (:literal %) (not= :map (get-in % [:binding :op]))) fields)
        defaults (into {}
                       (map (fn [[k v]] [(parse/node->data k) (assoc v ::default-type (infer ctx v))]))
                       (partition 2 (:children (env/attr-get pattern :or))))
        ctx (reduce note-binding-stop ctx (map ::default-type (vals defaults)))
        [ctx origin path] (track-path ctx (or (when (= input source) projection) {:path [] :type source}))
        projected (fn [key] {:origin origin :path (conj path key)})
        ctx (if-let [alias (env/attr-get pattern :as)]
              (bind-pattern ctx alias source nil {:origin origin :path path}) ctx)
        ctx (cond-> ctx missing
              (bind missing (if flat?
                              (absent-keys-type ctx source (map (comp first :literal) (filter :required? fields)))
                              (t/union (t/prim :map) t/nil-t))
                    :declaration missing-node))
        default-key (fn [{:keys [binding literal]}] (or (get defaults (:val binding)) (when literal (get defaults (first literal)))))
        ctx (reduce (fn [ctx {:keys [binding at selector literal required?] :as field}]
                      (let [key (first literal)
                            local (:val binding)
                            child (cond-> ctx (and handles-missing (= :map (:op binding))) (assoc ::inherited-missing? true))]
                        (cond
                          (and required? (default-key field))
                          (report! ctx at "TSP113-01" "a required binding cannot have a default")
                          (and literal (not= local key) (get defaults local) (get defaults key))
                          (report! ctx at "TSP113-01" "a binding has defaults under both its name and its key"))
                        (cond
                          (and literal required?) (bind-required-key child binding at key source handles-missing)
                          (and literal binding) (bind-map-entry child binding at key source outer-why (projected key) defaults)
                          literal ctx
                          binding (bind-map-selector child binding selector source outer-why projected defaults)
                          :else (do (infer ctx selector) ctx))))
                    ctx fields)]
    (when (and (not flat?) (or missing (seq summaries)))
      (coverage/uncovered! ctx pattern :alpha-binding-summary)
      (when (#{:warning :error} (get-in ctx [:opts :levels 'TSP113-02]))
        (report! ctx pattern "TSP113-02" "nested or computed destructuring summary is not checked" :severity :warning)))
    (let [result (when (and flat? (seq summaries))
                   (alpha-alias-types ctx pattern source fields
                                     (into {} (keep (fn [{:keys [literal] :as field}]
                                                      (when-let [default (default-key field)]
                                                        [(first literal) (::default-type default)]))) fields)))]
      (reduce-kv (fn [ctx key node] (bind-pattern ctx node (get result key t/unknown))) ctx summaries))))

(defn- binding-syntax! [ctx pattern params?]
  (when-let [version (destructuring/dialect (get-in ctx [:opts :clojure]))]
    (when (and (:pos pattern) (not (:synthetic pattern)))
      (when-let [[at message] (if params? (destructuring/vector-syntax-problem pattern true)
                                 (destructuring/syntax-problem version pattern))]
        (report! ctx (or at pattern) "TSP113-01" message))
      (when (= :opaque (:op pattern))
        (coverage/uncovered! ctx pattern :unsupported-binding-form)))))
