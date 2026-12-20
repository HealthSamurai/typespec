(in-ns 'typespec.check)

;; ---- assignability ----

(defn- located-unknown-result [type]
  (if-let [origin (t/unknown-source type)]
    (t/with-unknown-source t/unknown origin)
    t/unknown))

(defn- untyped-input? [ctx param type]
  (and (identical? type t/unknown) (or (not (:quiet ctx)) (::infer-return-provenance ctx))
       (not (env/tag-node param)) (not (:declared-parameter-type param))))

(defn- untyped-parameter [ctx param type]
  (if (untyped-input? ctx param type)
    (case (:op param)
      :sym (unknown-at ctx param type :untyped-parameter (:val param))
      (:map :vector) (unknown-at ctx param type :untyped-parameter-pattern nil)
      type)
    type))

(defn- untyped-rest-element [ctx param type]
  (if (and (= :sym (:op param)) (untyped-input? ctx param type))
    (unknown-at ctx param type :untyped-rest-element (:val param))
    type))

(def ^:private structured-origin-limit 64)
(def ^:private structured-source-limit 4)

(defn- unknown-leaf-origin [type]
  (when (= :unknown (:t type)) (t/unknown-source type)))

(defn- compatibility-leaf [type]
  (or (unknown-leaf-origin type)
      (when-let [sites (t/external-sites type)] {::external-sites sites})))

(defn- positional-unknown-origin [env actual expected]
  (let [source-items (:items actual)
        target-items (:items expected)
        size (max (count source-items) (count target-items))]
    (when (and (<= 1 size structured-origin-limit)
               (or (nil? source-items) (nil? target-items) (= (count source-items) (count target-items))))
      ;; An ordinary subtype check can stop at the first unproved position.
      ;; Check the remaining positions before attributing the diagnostic.
      (loop [index 0, origin nil]
        (if (= index size)
          origin
          (let [source (get source-items index (:of actual))
                target (get target-items index (:of expected))
                {:keys [status reasons]} (t/sub-result env source target)]
            (case status
              :proved (recur (inc index) origin)
              :inconclusive (when-let [site (and (= #{:unknown} reasons) (compatibility-leaf source))]
                              (when (or (nil? origin) (= origin site))
                                (recur (inc index) site)))
              nil)))))))

(defn- collection-unknown-origin [env actual expected]
  (let [items (:items actual)
        element-origin (when-not items (compatibility-leaf (:of actual)))]
    (when (or element-origin (and items (<= (count items) structured-origin-limit)
                                (some compatibility-leaf items)))
      (let [expected (t/resolve-t env expected)]
        (when (= :coll (:t expected))
          (if (or items (:items expected))
            (positional-unknown-origin env actual expected)
            element-origin))))))

(defn- map-origin-paths [{:keys [t req opt]}]
  (if (= :map-of t)
    [[:k] [:v]]
    (when (<= (+ (count req) (count opt)) structured-origin-limit)
      (concat (map #(vector :req %) (keys req)) (map #(vector :opt %) (keys opt))))))

(defn- single-structured-target? [env actual expected]
  (let [[member & others] (remove #(= :nil (:t %)) (t/members env expected))]
    (and (empty? others)
         (case (:t actual)
           :coll (= :coll (:t member))
           :union (#{:map :map-of :coll} (:t member))
           (#{:map :map-of} (:t member))))))

(defn- admit-structured-leaf [type [path _ presence?]]
  (if presence?
    (let [parent (pop (pop path))
          k (peek path)]
      (if (seq parent)
        (update-in type parent t/assoc-map-field k t/any)
        (t/assoc-map-field type k t/any)))
    (assoc-in type path t/any)))

(defn- structured-origin-proof [env actual expected located]
  (when (and (seq located) (single-structured-target? env actual expected))
    (let [sources (group-by second located)]
      (when (<= (count sources) structured-source-limit)
        ;; Keep all constraints except the source under investigation.
        (let [proved? (fn [paths]
                        (= :proved (:status (t/sub-result env (reduce admit-structured-leaf actual paths) expected))))
              [origin other] (keep (fn [[site paths]] (when (proved? paths) site)) sources)]
          (cond
            other nil
            origin origin
            ;; With two external inputs we have already established that
            ;; neither suffices alone. Require both together to prove the check.
            (and (= 2 (count sources))
                 (every? #(and (#{:missing-extern :missing-extern-var} (:reason %))
                               (:symbol %) (:file %) (:pos %)) (keys sources))
                 (proved? located))
            {::external-sites (sort-by (juxt :file #(get-in % [:pos :row]) #(get-in % [:pos :col]))
                                       (keys sources))}))))))

(defn- located-structured-leaf [actual path]
  (when-let [origin (compatibility-leaf (get-in actual path))]
    (let [parent-path (pop path)
          key (peek path)
          presence? (when (= :opt (peek parent-path))
                      (let [parent (get-in actual (pop parent-path))]
                        (and (recursive/presence-unchecked? parent key)
                             (= origin (t/map-key-presence-source parent key)))))]
      [path origin presence?])))

(defn- map-unknown-origin [env actual expected]
  (structured-origin-proof env actual expected
                           (keep #(located-structured-leaf actual %) (map-origin-paths actual))))

(defn- structured-child-paths [type]
  (case (:t type)
    (:map :map-of) (map-origin-paths type)
    :coll (if-let [items (:items type)]
            (when (<= (count items) structured-origin-limit)
              (map #(vector :items %) (range (count items))))
            [[:of]])
    :union (let [members (:types type)]
             (when (and (vector? members) (<= (count members) structured-origin-limit))
               (map #(vector :types %) (range (count members)))))
    nil))

(defn- located-structured-leaves [actual paths]
  (loop [pending paths, remaining structured-origin-limit, located []]
    (if-let [path (first pending)]
      (when (pos? remaining)
        (let [type (get-in actual path)
              leaf (located-structured-leaf actual path)
              children (map #(into path %) (structured-child-paths type))]
          (recur (concat children (rest pending)) (dec remaining)
                 (cond-> located leaf (conj leaf)))))
      located)))

(defn- nested-unknown-origin [env actual expected]
  (let [paths (structured-child-paths actual)]
    (when (some #(#{:map :map-of :coll :union} (:t (get-in actual %))) paths)
      (structured-origin-proof env actual expected (located-structured-leaves actual paths)))))

(defn- compatibility-unknown-origin [ctx actual expected reasons]
  (when (and (contains? reasons :unknown) (not coverage/*state*))
    (let [structured? (= #{:unknown} (disj reasons :key-presence))]
      (case (:t actual)
        :unknown (compatibility-leaf actual)
        :ref (t/unknown-source actual)
        :coll (or (when (= #{:unknown} reasons)
                    (collection-unknown-origin (:env ctx) actual expected))
                  (when structured? (nested-unknown-origin (:env ctx) actual expected)))
        (:map :map-of) (when structured?
                         (or (map-unknown-origin (:env ctx) actual expected)
                             (nested-unknown-origin (:env ctx) actual expected)))
        :union (when structured? (nested-unknown-origin (:env ctx) actual expected))
        nil))))

(defn- closed-map-note [env actual expected]
  (loop [a actual e expected subject "value" depth 0]
    (when (and a e (< depth 8))
      (let [s (t/resolve-t env a) t (t/resolve-t env e)]
        (when (= (:t s) (:t t))
          (case (:t s)
            :map (when (and (:exact-keys? t) (or (not (:complete-keys? s)) (:map-index s)))
                   (when-let [site (::t/closed-map-site (meta t))]
                     (assoc site :message
                            (str "closed Malli map requires proof that the " subject " has no extra keys"))))
            :fn (when (= 1 (count (:arities s)) (count (:arities t)))
                  (recur (:ret (first (:arities s))) (:ret (first (:arities t)))
                         "callback result" (inc depth)))
            :coll (when-not (:items t)
                    (recur (:of s) (:of t) "collection element" (inc depth)))
            nil))))))

(defn- incomplete-problem [ctx actual expected {:keys [reasons]}]
  ["TSP210-01"
   (str "compatibility not checked: " (show-ref ctx actual) " to " (show-ref ctx expected)
        " (" (str/join ", " (sort (map name reasons))) ")")
   (let [origin (compatibility-unknown-origin ctx actual expected reasons)
         closure (when (contains? reasons :key-presence) (closed-map-note (:env ctx) actual expected))]
     (cond-> {:severity (if (:strict (:opts ctx)) :error :warning) :reasons reasons}
       (::external-sites origin)
       (assoc :related (mapv (fn [{:keys [symbol file pos]}]
                               {:file file :pos pos :message (str "possible source of the unknown type at undeclared external call " symbol)})
                             (::external-sites origin)))
       (and origin (not (::external-sites origin))) (assoc :unknown-origin origin)
       closure (update :related (fnil conj []) closure)))])

(defn- length-message [actual expected]
  (str "expected collection length " (length/describe expected) ", got " (length/describe actual)))

(defn- show-map-key [key]
  (if (nil? key) "nil" (str key)))

(defn- nested-type-problem [ctx code {:keys [path missing-key unexpected-key actual expected length?] :as problem}]
  (when (seq path)
    (let [missing? (contains? problem :missing-key)
          extra? (contains? problem :unexpected-key)]
      [(cond missing? "TSP2741" extra? "TSP2353" length? "TSP330-01" :else code)
       (str "at " (pr-str path) ": "
            (cond missing? (str "required key " (show-map-key missing-key) " is missing")
                  extra? (str "key " (show-map-key unexpected-key) " is not allowed in this closed map")
                  length? (length-message actual expected)
                  :else (str (show-ref ctx actual) " is not assignable to " (show-ref ctx expected))))
       {:type-path path}])))

(defn- nested-platform-problem [ctx code actual expected result]
  (when-let [{:keys [path platform-origin expected]}
             (t/nested-platform-mismatch (:env ctx) actual expected result)]
    [code (str "at " (pr-str path) ": " (show-ref ctx platform-origin)
               " may be nil, expected " (show-ref ctx expected))
     {:type-path path}]))

(defn- exact-map-mismatch [env actual expected result]
  (let [maps (remove #(= :nil (:t %)) (t/members env expected))]
    (when (and (seq maps) (every? :exact-keys? maps))
      (let [mismatch (t/structural-mismatch-path env actual expected result)]
        (when (or (contains? mismatch :unexpected-key)
                  (and (not (:fresh actual))
                       (keyword? (first (:path mismatch)))
                       (:actual mismatch) (:expected mismatch)
                       (not (or (contains? mismatch :missing-key)
                                (:length? mismatch)))))
          mismatch)))))

(defn- map-of-field-problem [ctx code actual expected]
  ;; A general dictionary may have no entries. A mismatch with a required
  ;; shape is a missing guarantee, not proof that a specific key is absent.
  (let [env (:env ctx)
        source (when (#{:ref :map} (:t actual)) (t/resolve-t env actual))
        target (when (and (= :map (:t source)) (not (:fresh source)))
                 (t/resolve-t env expected))]
    (when (= :map (:t target))
      (some (fn [[k contract]]
              (let [value (some->> (get (:req source) k) (t/resolve-t env))]
                (when (and (= :map-of (:t value)) (zero? (first (length/bounds value))))
                  (let [shape (t/resolve-t env contract)
                        keys (keys (:req shape))]
                    (when (and (= :map (:t shape)) (seq keys)
                               (= :mismatch (:status (t/sub-result env value shape))))
                      [code (str "at " (pr-str [k]) ": " (show-ref ctx value)
                                 " does not guarantee required " (if (next keys) "keys " "key ")
                                 (str/join ", " (map show-map-key keys)))
                       {:type-path [k]}])))))
            (:req target)))))

(defn- spec-field-note [ctx actual expected result]
  ;; Keep the primary message and anchor stable for existing baselines.
  ;; Only follow unambiguous named fields, never a guessed union branch.
  (let [env (:env ctx)]
    (when (and (= :mismatch (:status result))
               (= :map (:t (t/resolve-t env actual)))
               (= :map (:t (t/resolve-t env expected))))
      (when-let [path (:path (t/structural-mismatch-path env actual expected result))]
        (let [field (fn [type]
                      (reduce (fn [current key]
                                (let [m (t/resolve-t env current)]
                                  (or (get (:req m) key) (get (:opt m) key) (reduced nil))))
                              type path))
              contract (field expected)
              {:keys [file pos]} (when (= :ref (:t contract)) (get-in env [:specs (:name contract)]))]
          (when (and file pos)
            (when-let [value (field actual)]
              (when (= :mismatch (:status (t/sub-result env value contract)))
                {:file file :pos pos
                 :message (str "at " (pr-str path) ": " (show-ref ctx value)
                               " is not assignable to " (show-ref ctx contract))}))))))))

(defn- mismatch-note [ctx actual expected result]
  (or (when (= :class (:t actual)) (::t/class-origin (meta actual)))
      (when (= :class (:t expected)) (::t/class-origin (meta expected)))
      (spec-field-note ctx actual expected result)))

(defn- fresh-field-problems [ctx actual fields]
  (for [[k v] (:req actual)
        :let [expected (get fields k)
              result (when expected (t/sub-result (:env ctx) v expected))]
        :when (and expected (not= :proved (:status result)))]
    (if (= :inconclusive (:status result))
      (conj (incomplete-problem ctx v expected result) [:value k])
      (if-let [nested (when (= :map (:t v))
                        (t/structural-mismatch-path (:env ctx) v expected result))]
        (conj (nested-type-problem ctx "TSP2322" (update nested :path #(into [k] %))) [:value k])
        ["TSP2322" (str "value of " (show-map-key k) ": " (t/show (eff ctx v))
                        " is not assignable to " (show-ref ctx expected)) nil [:value k]]))))

(defn- unexpected-key-problems [env actual expected target]
  ;; An open inferred shape only describes the keys we have seen.
  (when (and (:fresh actual) (or (not (:inferred target)) (:complete-keys? target)))
    (let [known (concat (keys (:req target)) (keys (:opt target)))]
      (for [k (keys (:req actual))
            :when (and (not (contains? (:req target) k)) (not (contains? (:opt target) k))
                       (not (and (qualified-keyword? k) (get-in env [:specs k])))
                       ;; A qualified key with no spec is already reported as TSP2304.
                       (not (and (qualified-keyword? k) (contains? (:key-nss env) (namespace k))))
                       (or (:exact-keys? target) (qualified-keyword? k) (suggestions/similar k known)))]
        (if (:exact-keys? target)
          ["TSP2353" (str "key " (show-map-key k) " is not allowed in this closed map") nil [:key k]]
          ["TSP2353" (str "unknown key " k " in a literal of " (t/show expected) (suggestions/hint-suffix k known)) nil [:key k]])))))

(defn- fresh-problems [ctx actual expected status]
  ;; After a successful subtype check only unexpected literal keys can
  ;; produce diagnostics. Do not compare each field a second time.
  (when (or (:fresh actual) (and (not= :proved status) (::known-map-fields (meta actual))))
    (let [env (:env ctx)
          [m & others :as ms] (remove #(= :nil (:t %)) (t/members env expected))
          fields #(merge (:opt %) (:req %))]
      (when (and m (every? #(= :map (:t %)) ms))
        (if (seq others)
          ;; Only fields with the same contract in all branches are comparable.
          (when-not (= :proved status)
            (let [alternatives (map fields others)
                  shared (into {} (filter (fn [[k v]] (every? #(= v (get % k)) alternatives))) (fields m))]
              (filter #(= "TSP2322" (first %)) (fresh-field-problems ctx actual shared))))
          (let [rest-type (when (:string-keys? m) (get-in m [:map-index :v]))
                extras (when-not rest-type (unexpected-key-problems env actual expected m))]
            (if (= :proved status)
              extras
              (concat
               (for [k (keys (:req m)) :when (not (contains? (:req actual) k))]
                 (cond-> ["TSP2741" (str "required key " (show-map-key k) " of " (t/show expected) " is missing")]
                   (:string-keys? m) (conj {:type-path [k]})))
               (fresh-field-problems ctx actual (if rest-type
                                                  (merge (zipmap (filter string? (keys (:req actual))) (repeat rest-type)) (fields m))
                                                  (fields m)))
               extras))))))))

(defn- tagged-map-target [source targets]
  ;; Only a required literal can select a branch. An open or optional
  ;; discriminator in a sibling leaves the choice ambiguous.
  (when (and (<= 2 (count targets) 32) (every? #(= :map (:t %)) targets))
    (let [choices (for [[key value] (:req source)
                        :when (and (= :lit (:t value)) (or (string? (:val value)) (keyword? (:val value))))
                        :let [tag (:val value)
                              possible (remove (fn [target]
                                                 (let [field (get-in target [:req key])]
                                                   (or (and (= :lit (:t field)) (not= tag (:val field)))
                                                       (contains? (::t/excluded-tags field) tag))))
                                               targets)]
                        :when (and (= 1 (count possible))
                                   (= tag (get-in (first possible) [:req key :val])))]
                    [(first possible) [key tag]])]
      (when (= 1 (count choices)) (first choices)))))

(defn- missing-req
  "Find a missing required key in the single applicable map contract."
  [ctx actual expected]
  (let [env (:env ctx)
        am (remove #(= :nil (:t %)) (t/members env actual))
        em (remove #(= :nil (:t %)) (t/members env expected))]
    (when (and (= 1 (count am)) (= :map (:t (first am))) (not (t/nilable? env actual)))
      (let [source (first am)
            [target tag] (if (= 1 (count em)) [(first em)] (tagged-map-target source em))]
        (when (= :map (:t target))
          (when-let [[k] (seq (remove #(or (contains? (:req source) %)
                                          (recursive/presence-unchecked? source %))
                                      (keys (:req target))))]
            [k (and (contains? (:opt source) k) (not= t/never (get-in source [:opt k]))) tag]))))))

(defn- tagged-key-message [missing [key tag] returned?]
  (str (if returned? "returned map" "map") " with " (show-map-key key) " = " (pr-str tag)
       " requires key " (show-map-key missing)))

(defn- compatible-collection-kind? [source target]
  (and (= :coll (:t source) (:t target))
       (or (nil? (:kind target)) (= (:kind source) (:kind target))
           (and (= :sequential (:kind target)) (#{:seq :vector :sequential} (:kind source))))))

(defn- length-problem [target message]
  (let [origin (::t/length-origin (meta target))]
    (cond-> ["TSP330-01" message]
      origin (conj {:related [origin]}))))

(defn- collection-union-length-problem [members target]
  (when (and (:items target)
             (every? :items members)
             (every? #(compatible-collection-kind? % target) members)
             (some #(not (length/subset? % target)) members))
    (let [bounds (map length/bounds members)
          lower (apply min (map first bounds))
          upper (when (every? second bounds) (apply max (map second bounds)))]
      (length-problem target (length-message (length/with-bounds {} lower upper) target)))))

(defn- collection-length-message [node source target]
  (if (and (= [1 nil] (length/bounds target)) (= [0 nil] (length/bounds source)))
    (let [expr (when (and node (not (:synthetic node)))
                 (or (:display node) (parse/unparse node)))]
      (str (if (and (seq expr) (<= (count expr) 80)) expr "collection")
           " may be empty, expected at least one element"))
    (length-message source target)))

(defn- collection-problem [ctx node actual expected]
  (let [env (:env ctx)
        am (t/members env actual)
        em (t/members env expected)
        source (first am)
        target (t/collection-target source (first em))
        map-source (when (and (or (#{:map :map-of} (:t target))
                                  (and (some? (:counted-max (first em))) (not (:kind target))))
                              (length/constrained? target))
                     (t/map-length source))
        a (:items source)
        e (:items target)
        packed? (and (= :sequential (:kind target)) (#{:seq :vector :sequential} (:kind source)))]
    (when (= 1 (count em))
      (cond
        (next am) (when-not (some? (:counted-max (first em)))
                    (collection-union-length-problem am target))

        (and a e (or packed? (= :vector (:kind source) (:kind target))))
        (let [label (if packed? "sequence" "vector")]
          (if (not= (count a) (count e))
            ["TSP330-01" (str "expected " label " length " (count e) ", got " (count a))]
            (first (keep-indexed (fn [i item]
                                  (let [target (nth e i)]
                                    (when (= :mismatch (:status (t/sub-result env item target)))
                                      ["TSP2345" (str label " element " i ": " (show-ref ctx (eff ctx item))
                                                       " is not assignable to " (show-ref ctx target))])))
                                a))))

        (and (compatible-collection-kind? source target)
             (or (length/constrained? target) (and e (length/constrained? source)))
             (not (length/subset? source target)))
        (length-problem target (collection-length-message node source target))

        (length/repeated-item? source target)
        ["TSP2345" "collection must contain distinct elements"]

        (and map-source (not (length/subset? map-source target)))
        (length-problem target (collection-length-message node map-source target))))))

(defn- possible-java-downcast? [ctx actual expected]
  (let [env (dissoc (:env ctx) :strict-nil)
        actual (t/resolve-t env actual)
        expected (t/resolve-t env expected)]
    (and (or (:platform actual) (::java-non-null (meta actual)))
         (= :class (:t actual) (:t expected))
         (not= (:name actual) (:name expected))
         (t/sub? env expected actual)
         (not (t/sub? env actual expected)))))

;; Identity (including under shadowing) is the same as for an ordinary
;; Object binding ID. Keep lexical evidence independent of flow joins.
(deftype LocatedBinding [pos path sequence-members])
(deftype NullableInitializer [pos site])
(deftype DeclaredBinding [pos])

(defn- nullable-binding-details [ctx local]
  (let [id (get (:binding-ids ctx) local)
        ^LocatedBinding binding (when (instance? LocatedBinding id) id)
        path (or (when binding (.-path binding)) (get-in ctx [:projections local :path]))
        step (peek path)
        ;; Keep internal selectors out of public diagnostic paths.
        public (when (seq path)
                 (mapv #(if (and (map? %) (contains? % :seq-index)) (:seq-index %) %) path))
        valid? (and public (every? #(or (ident? %) (string? %) (number? %) (boolean? %) (nil? %)) public))
        message (when binding
                  (cond
                    (and (map? step) (:seq-index step)) (str "destructured from sequence index " (:seq-index step))
                    valid? (str "bound from " (pr-str public))
                    (and (nil? (.-path binding)) (:strict-nil (:opts ctx)))
                    "a Java type hint does not exclude nil"))]
    (cond-> {}
      valid? (assoc :binding-path public)
      (and (not valid?) (instance? NullableInitializer id))
      (assoc :related [{:file (:file (:file ctx)) :pos (.-pos ^NullableInitializer id)
                        :message "this expression can produce nil"}])
      message (assoc :related [{:file (:file (:file ctx)) :pos (.-pos binding) :message message}]))))

(defn- malli-return-site [entry]
  (when (and (= :hints (:source entry)) (not (:sidecar? entry)))
    (when-let [pos (get-in entry [:parts :name :return-schema-pos])]
      {:file (:file entry) :pos pos :message "Malli return schema"})))

(defn- source-call-site [ctx node]
  (when (and (= :list (:op node)) (not (:synthetic node)))
    (when-let [op (proofs/stable-proof-head ctx node)]
      (let [entry (get-in ctx [:env :vars op])
            pos (get-in entry [:parts :name :pos])]
        (when (and pos (:file entry) (not (get-in ctx [:env :macros op])))
          (or (malli-return-site entry) {:file (:file entry) :pos pos :message "function defined here"}))))))

(defn- local-union-details [ctx node]
  (when-not (:synthetic node)
    (let [id (get-in ctx [:binding-ids (:val node)])
          pos (cond
                (instance? ValueInitializer id) (.-pos ^ValueInitializer id)
                (instance? NullableInitializer id) (.-pos ^NullableInitializer id)
                (instance? LocatedBinding id) (.-pos ^LocatedBinding id))]
      (cond
        (and (instance? LocatedBinding id) (seq (.-path ^LocatedBinding id)))
        (nullable-binding-details ctx (:val node))
        pos {:related [{:file (get-in ctx [:file :file]) :pos pos
                        :message "this expression supplies the local value"}]}))))

(defn- local-value-details [ctx local message]
  (let [id (get-in ctx [:binding-ids local])]
    (if (instance? DeclaredBinding id)
      {:related [{:file (get-in ctx [:file :file]) :pos (.-pos ^DeclaredBinding id) :message message}]}
      (local-union-details ctx {:op :sym :val local}))))

(defn- nullable-sites [ctx node actual]
  (let [local (when (and (= :sym (:op node)) (not (:synthetic node))) (:val node))
        details (when local (nullable-binding-details ctx local))
        id (when local (get-in ctx [:binding-ids local]))
        source (if (instance? NullableInitializer id)
                 (.-site ^NullableInitializer id)
                 (source-call-site ctx node))]
    (if-let [site (or (::nil-note (meta actual)) source)]
      (cond-> (update details :related (fnil conj []) site)
        source (assoc :reasons #{:nullable-return}))
      (or (not-empty details)
          (when (and local (instance? DeclaredBinding (get-in ctx [:binding-ids local])))
            (local-value-details ctx local "value bound here"))
          (when (and (= :list (:op node)) (not (:synthetic node))
                     (#{'clojure.core/get 'clojure.core/get-in} (proofs/stable-proof-head ctx node)))
            (let [receiver (second (:children node))]
              (if (= :sym (:op receiver))
                (local-value-details ctx (:val receiver) "lookup input bound here")
                (when-let [site (source-call-site ctx receiver)]
                  {:related [site]}))))))))

(declare ^:private sequence-nil-reason)

(defn- nullable-details [ctx node actual]
  (let [reason (or (::t/nil-reason (meta actual))
                   (when (and (= :sym (:op node)) (not (:synthetic node)))
                     (let [id (get-in ctx [:binding-ids (:val node)])]
                       (when (and (instance? LocatedBinding id) (.-sequence-members ^LocatedBinding id))
                         (sequence-nil-reason ctx id)))))]
    (cond-> (nullable-sites ctx node actual)
      reason (assoc :reasons #{reason})
      (and (#{:nullable-lookup :stored-nil} reason) (::lookup-site (meta actual)))
      (update :related (fnil conj []) (::lookup-site (meta actual))))))

(defn- exception-message-fix [ctx node expected]
  (let [{:keys [row col end-row end-col]} (:pos node)]
    (when (and (not (:synthetic node)) (empty? (:meta node))
               (= 'clojure.core/ex-message (proofs/stable-proof-head ctx node))
               (every? pos-int? [row col end-row end-col])
               (neg? (compare [row col] [end-row end-col]))
               (t/sub? (:env ctx) (t/lit "") expected))
      [{:risk "review" :title "Use an empty string when the exception has no message"
        :edits [{:range {:start [row col] :end [row col]} :text "(clojure.core/or "}
                {:range {:start [end-row end-col] :end [end-row end-col]} :text " \"\")"}]}])))

(defn- stored-nil-fix [ctx node expected]
  (when (and (= :sym (:op node)) (not (:synthetic node))
             (empty? (:directives node)) (empty? (:meta node)))
    (when-let [fallback (get (::literal-defaults ctx) (get-in ctx [:binding-ids (:val node)]))]
      (let [{:keys [row col end-row end-col]} (:pos node)
            local (:val node)]
        (when (and (every? pos-int? [row col end-row end-col])
                   (= row end-row) (= (- end-col col) (count (str local)))
                   (= :proved (:status (t/sub-result (:env ctx) (t/lit (:val fallback)) expected))))
          [{:risk "review" :title (str "Use the :or default when " local " is nil")
            :edits [{:range {:start [row col] :end [end-row end-col]}
                     :text (str "(if (clojure.core/nil? " local ") " (pr-str (:val fallback)) " " local ")")}]}])))))

(defn- nil-threading-fix [call arg]
  (when (= 2 (count (:children call)))
    (let [[head input] (:children call)
          start (juxt :row :col)
          end (juxt :end-row :end-col)
          a (start (:pos head))
          b (end (:pos head))
          c (start (:pos arg))
          d (end (:pos arg))]
      ;; Only move the operator of a direct written call. Threading and
      ;; macro expansions can supply input from outside this source range.
      (when (and (identical? input arg)
                 (every? #(and (not (:synthetic %)) (empty? (:meta %)) (empty? (:directives %)))
                         [call head arg])
                 (every? pos-int? (concat a b c d))
                 (neg? (compare a b)) (not (pos? (compare b c))) (neg? (compare c d))
                 (neg? (compare d (end (:pos call)))))
        [{:risk "review" :title (str "Skip " (:val head) " when its input is nil")
          :edits [{:range {:start a :end b} :text "clojure.core/some->"}
                  {:range {:start d :end d} :text (str " " (:val head))}]}]))))

(defn- report-nullable-local! [ctx node actual message]
  (report! ctx node "TSP2531" message (nullable-details ctx node actual)))

(defn- atom-entry-mismatch [env path actual expected]
  ;; assoc-in can create a partial entry when the outer key is absent.
  ;; Only name a field required by every allowed entry shape.
  (let [entries (fn [ty]
                  (let [maps (t/members env ty)]
                    (when (every? #(= :map-of (:t %)) maps)
                      (mapcat #(t/members env (:v %)) maps))))
        targets (entries expected)]
    (when (and (seq targets) (every? #(= :map (:t %)) targets))
      (let [required (apply set/intersection (map #(set (keys (:req %))) targets))]
        (when-let [missing (and (seq required)
                                (some (fn [entry]
                                        (when (= :map (:t entry))
                                          (first (sort-by str (remove #(contains? (:req entry) %) required)))))
                                      (entries actual)))]
          (str "assoc-in at " (parse/unparse path)
               " can leave an atom entry without required key " (show-map-key missing)))))))

(defn- union-mismatch [ctx node actual expected]
  ;; Only isolate alternatives when every member has a decisive result.
  (when (and (= :union (:t actual)) (<= (count (:types actual)) 16)
             (empty? (:directives node)) (not (env/tag-node node)))
    (let [local? (and (= :sym (:op node)) (contains? (:locals ctx) (:val node)))
          nil-note (::nil-note (meta actual))
          lookup? (and nil-note (= :list (:op node)) (not (:synthetic node))
                       (keyword? (:val (first (:children node)))))
          site (source-call-site ctx node)]
      (when (or local? site lookup?)
        (let [parts (group-by #(:status (t/sub-result (:env ctx) % expected)) (:types actual))
              rejected (:mismatch parts)
              [value & others] (remove #(= :nil (:t %)) rejected)
              note (when (and (= :class (:t value)) (empty? others))
                     (::t/class-origin (meta value)))]
          (when (and (seq rejected) (seq (:proved parts)) (empty? (:inconclusive parts)))
            [(str (cond
                    local? (str (parse/unparse node) " can be ")
                    lookup? (str "the value of " (:val (first (:children node))) " can be ")
                    :else (str "the return type of " (parse/unparse (first (:children node))) " includes "))
                  (show-ref ctx (apply t/union rejected))
                  ", which is not assignable to " (show-ref ctx expected))
             (cond-> (cond
                       local? (local-union-details ctx node)
                       site {:related [site]})
               (and nil-note (some #(= :nil (:t %)) rejected))
               (update :related (fnil conj []) nil-note)
               note (update :related (fnil conj []) note))]))))))

(defn- callback-var-type [ctx node actual expected]
  (when (and (= :class (:t actual)) (= "clojure.lang.Var" (:name actual))
             (callback-signature ctx expected))
    (let [root (or (referenced-var-value (assoc ctx :quiet true) node actual t/unknown) t/unknown)]
      ;; A Var itself passes a truthiness guard even when its root is nil.
      ;; Invoking it still fails, including for a nilable callback contract.
      (if (t/nilable? (:env ctx) root)
        (assoc actual :as "clojure.lang.Var (root can be nil)")
        root))))

(defn- callback-comparison-type [ctx node actual expected]
  ;; Adapt only the comparison view. The stored value remains a Var for
  ;; deref, var-get and ordinary class checks.
  (if (and (= :map (:t actual)) (or (:fresh actual) (::known-map-fields (meta actual)))
           (some :var-symbols (vals (:req actual))))
    (let [[target & others] (remove #(= :nil (:t %)) (t/members (:env ctx) expected))]
      (if (and (empty? others) (= :map (:t target)))
        (reduce-kv (fn [shape k v]
                     (if-let [root (when-let [contract (or (get (:req target) k) (get (:opt target) k))]
                                     (callback-var-type ctx node v contract))]
                       (assoc-in shape [:req k] root)
                       shape))
                   actual (:req actual))
        actual))
    (or (callback-var-type ctx node actual expected) actual)))

(defn- element-mismatch-note [ctx node items index value element nullable?]
  (let [env (:env ctx)
        ;; The mismatch survives accepting nil. Inspect the remaining map
        ;; only when there is one possible shape on each side.
        nested (when-not nullable?
                 (let [actual (t/remove-nil env value)
                       expected (t/remove-nil env element)]
                   (when (= :map (:t (t/resolve-t env actual)) (:t (t/resolve-t env expected)))
                     (t/structural-mismatch-path env actual expected nil))))
        child (when (and (some? index) (= :vector (:op node)) (not (:synthetic node))
                         (= (count items) (count (:children node))))
                (at-type-path (get (:children node) index) (:path nested)))
        site (or (when (and (:pos child) (not (:synthetic child)))
                   {:pos (:pos child) :file (get-in ctx [:file :file])})
                 (source-call-site ctx node)
                 (when (= :sym (:op node))
                   (first (:related (local-value-details ctx (:val node) nil))))
                 {:pos (:pos node) :file (get-in ctx [:file :file])})
        label (if (some? index) (str "element " index) "collection element")]
    (when (:pos site)
      (assoc site :message
             (cond
               (contains? nested :missing-key)
               (str label " does not guarantee required path " (pr-str (:path nested)))
               nested (str label " " (second (nested-type-problem ctx "TSP2345" nested)))
               nullable? (str label " may be nil, expected " (show-ref ctx element))
               :else (str label " has type " (show-ref ctx value) ", expected " (show-ref ctx element)))))))

(defn- collection-element-details [ctx node actual expected]
  (let [env (:env ctx)
        [source & others] (t/members env actual)]
    (when (and (nil? others) (= :coll (:t source)))
      (let [[target & more] (remove #(= :nil (:t %)) (t/members env expected))]
        ;; Relax only the element contract. A wrong kind or count still fails.
        (when (and (nil? more) (= :coll (:t target)) (:of target) (not (:items target))
                   (= :proved (:status (t/sub-result env source (assoc target :of t/any)))))
          (let [element (:of target)
                optional (t/union element t/nil-t)
                nullable? (= :proved (:status (t/sub-result env source (assoc target :of optional))))
                contract (if nullable? element optional)
                items (:items source)
                mismatch (fn [item] (= :mismatch (:status (t/sub-result env item contract))))
                index (first (keep-indexed (fn [i item] (when (mismatch item) i)) items))
                value (if items (get items index) (:of source))]
            (when (and value (or (some? index) (mismatch value)))
              (let [note (element-mismatch-note ctx node items index value element nullable?)]
                (cond-> {:reasons #{(if nullable? :nullable-element :collection-element)}}
                  note (assoc :related [note]))))))))))

(defn- raw-problems*
  "Why a value of type `actual` (written as `node`) cannot be used as `expected`. Empty when it can."
  [ctx node actual expected]
  (let [env (:env ctx) actual (callback-comparison-type ctx node (eff ctx actual) expected)
        bypasses (::compatibility-bypasses ctx)
        result (t/sub-result (cond-> env (or bypasses coverage/*state*) (assoc ::t/track-bypasses? true))
                             actual expected)
        nested-error (when (= :mismatch (:status result))
                       (or (nested-platform-problem ctx "TSP2531" actual expected result)
                           (nested-type-problem ctx (if (:fresh actual) "TSP2322" "TSP2345")
                                                (or (exact-map-mismatch env actual expected result) result))
                           (map-of-field-problem ctx "TSP2345" actual expected)))
        field-errors (when-not (or nested-error (:generic-failure actual))
                       (fresh-problems ctx actual expected (:status result)))
        collection-error (when (and (= :mismatch (:status result)) (not nested-error) (empty? field-errors))
                           (collection-problem ctx node actual expected))]
    (when (and bypasses (seq (:assumptions result)))
      (vswap! bypasses into (:assumptions result)))
    (doseq [assumption (:assumptions result)]
      (coverage/trusted! ctx assumption))
    (cond
      (:generic-failure actual) []
      (= :proved (:status result)) (or field-errors [])
      nested-error [nested-error]
      (seq field-errors) field-errors
      (= :inconclusive (:status result)) [(incomplete-problem ctx actual expected result)]
      collection-error [collection-error]
      (and (not (#{:nil :map} (:op node))) (t/nilable? env actual) (not (t/nilable? env expected))
           (t/sub? env (t/remove-nil env actual) expected))
      (let [local (when (= :sym (:op node)) (:val node))
            details (nullable-details ctx node actual)
            fixes (case (::t/nil-reason (meta actual))
                    :exception-message (exception-message-fix ctx node expected)
                    :stored-nil (stored-nil-fix ctx node expected)
                    (nil-threading-fix (::parser-call ctx) node))
            details (cond-> details fixes (assoc :fixes fixes))
            why (if local (get-in ctx [:why local]) (why-of ctx node actual))]
        [(cond-> ["TSP2531" (str (or (:display node) (parse/unparse node)) " may be nil" (when why (str ": " why)))]
           (seq details) (conj details))])
      (and (or (env/tag-node node) (::explicit-hint (meta actual)))
           (possible-java-downcast? ctx actual expected))
      [(incomplete-problem ctx actual expected {:reasons #{:java-downcast}})]
      :else
      (if-let [[k opt? tag] (missing-req ctx actual expected)]
        [["TSP2741" (str (if tag (tagged-key-message k tag false)
                               (str "required key " (show-map-key k) " is missing in " (t/show actual)))
                         (when opt? " (it is optional there)"))]]
        (let [note (mismatch-note ctx actual expected result)
              entry (when-let [path (::atom-assoc-path ctx)] (atom-entry-mismatch env path actual expected))
              [mismatch origin] (when-not entry (union-mismatch ctx node actual expected))
              details (if note (update origin :related #(into [note] %)) origin)
              reason (some #(get (meta %) ::macros/argument-reason) (:related details))
              details (cond-> details reason (assoc :reasons #{reason}))
              details (or details (collection-element-details ctx node actual expected))]
          [(cond-> ["TSP2345" (or entry mismatch
                                  (str (show-ref ctx actual) " is not assignable to " (show-ref ctx expected)))]
             (seq details) (conj details))])))))

(defn- raw-problems [ctx node actual expected]
  (timings/measured :assignability (raw-problems* ctx node actual expected)))

(defn- origins-at [origins path]
  (seq (keep (fn [[prefix origin]] (when (= prefix path) origin)) origins)))

(defn- provider-origins [env expected path seen]
  (case (:t expected)
    :ref (let [name (:name expected)
               entry (get-in env [:specs name])]
           (when-not (contains? seen name)
             (if-let [origins (seq (:schema-origins entry))]
               (loop [fields (mapv #(if (integer? %) :items %) path)]
                 (or (origins-at origins fields)
                     (when (seq fields)
                       (or (origins-at origins (conj (pop fields) :additional-properties))
                           (recur (pop fields))))))
               (provider-origins env (:type entry) path (conj seen name)))))
    :union (mapcat #(provider-origins env % path seen) (:types expected))
    :map (when-let [[field & tail] (seq path)]
           (provider-origins env (or (get (:req expected) field) (get (:opt expected) field)
                                     (get-in expected [:map-index :v])) tail seen))
    :coll (when-let [[index & tail] (seq path)]
            (provider-origins env (or (get (:items expected) index) (:of expected)) tail seen))
    nil))

(defn- annotate-schema-problem [ctx expected [code message details location :as problem]]
  (let [env (:env ctx)]
    (if (:schema-types? env)
      (let [path (or (:type-path details) (when location [(second location)]))
            origins (provider-origins env expected path #{})]
        (if (seq origins)
          [code message (cond-> (update details :related
                                        (fn [prior]
                                          (into (vec prior)
                                                (map (fn [{:keys [file pointer]}]
                                                       {:file file :pos externs/position :schema-pointer pointer
                                                        :message "JSON Schema declaration"}))
                                                (distinct origins))))
                          (and (= :value (first location)) (seq path)) (assoc :type-path path))
           location]
          problem))
      problem)))

(defn- problems [ctx node actual expected]
  (let [issues (raw-problems ctx node actual expected)]
    (if (:schema-types? (:env ctx))
      (map #(annotate-schema-problem ctx expected %) issues)
      issues)))

(defn- problem-site [node code [role field]]
  ;; Identical unchecked contracts on different fields otherwise collapse
  ;; into a single warning on the enclosing map. Keep overload selection
  ;; on the original argument and move only the emitted diagnostic.
  (or (when (and (= "TSP210-01" code) (= :value role)
                 (= :map (:op node)) (not (:synthetic node)))
        (some (fn [[k v]]
                (when (and (#{:kw :str} (:op k)) (= field (:val k))
                           (:pos v) (not (:synthetic v)))
                  v))
              (partition 2 (:children node))))
      node))

(defn- assignable! [ctx node actual expected]
  (let [issues (problems ctx node actual expected)]
    (when (and coverage/*state* (not (:generic-failure actual)) (empty? issues))
      (coverage/checked! ctx nil :assignment))
    (doseq [[code msg extra location] issues]
      (apply report! ctx (problem-site node code location) code msg (mapcat identity extra)))))
