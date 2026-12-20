(in-ns 'typespec.check)

(defn- rand-nth-result [ctx arg source]
  (if (report-invalid-sequence-args! ctx 'rand-nth [arg] [source])
    t/unknown
    (let [members (t/members (:env ctx) (eff ctx source))
          known-empty? #(and (not= :nil (:t %)) (= 0 (second (sequence-member-bounds %))))]
      (when-let [bad (first (filter unordered-collection? members))]
        (report! ctx arg "TSP2345" (str "rand-nth cannot index " (t/show bad))))
      (when (some #(and (not (unordered-collection? %)) (known-empty? %)) members)
        (report! ctx arg "TSP330-02" "rand-nth cannot index an empty collection"))
      (t/with-assumption
       (apply t/union
              (for [member members]
                (cond
                  (#{:nil :never} (:t member)) member
                  (or (unordered-collection? member) (known-empty? member)) t/never
                  (:items member) (apply t/union (:items member))
                  :else (member-element member))))
       (t/assumption source)))))

(defmethod special 'rand-nth [ctx node _]
  (let [args (args-of node)
        types (mapv #(eff ctx (infer ctx %)) args)]
    (if (= 1 (count types))
      (rand-nth-result ctx (first args) (first types))
      (do (report! ctx node "TSP2554" "rand-nth expects one argument") t/unknown))))

(defn- infer-nth-positions [ctx index members values default-type]
  (let [candidates (mapv (fn [value] [value (checked-int-index value)]) values)
        positions (vec (distinct (keep second candidates)))
        accesses (for [i positions, member members
                       :let [bounds (when (or (= :coll (:t member)) (= :string (:name member)) (:java-random-access-list? member)
                                              (literal-string-size member) (array-component member))
                                      (sequence-member-bounds member))]]
                   [i member bounds (when bounds (indexed-get-position bounds i))])]
    (when-let [[bad] (first (filter (comp nil? second) candidates))]
      (report! ctx index "TSP330-02" (str "index " bad " cannot be represented as a JVM int")))
    (when-let [[i _ bounds] (and (nil? default-type) (first (filter #(= :absent (last %)) accesses)))]
      (report! ctx index "TSP330-02"
               (str "index " i
                    (if (and (= 1 (count values)) (every? #(= :absent (last %)) accesses)) " is" " may be")
                    " out of bounds for length " (length/describe (apply length/with-bounds {} bounds)))))
    (if (seq positions)
      (apply t/union
             (for [[i member _ presence] accesses
                   :let [prefix-item (sequence-prefix-item member i)]]
               (cond
                 (= :never (:t member)) t/never
                 (= :nil (:t member)) (or default-type t/nil-t)
                 (and default-type (neg? i) (invalid-position-input? false member)) default-type
                 (= :absent presence) (or default-type t/never)
                 (:items member) (nth (:items member) i)
                 (and (:java-random-access-list? member) (:java-list-items member)) (nth (:java-list-items member) i)
                 prefix-item prefix-item
                 (= :present presence) (member-element member)
                 :else (t/union (elem-type ctx member) (or default-type t/never)))))
      t/unknown)))

(defn- checked-nth [ctx [c index] [source idx default-type] direct?]
  (let [ty (eff ctx source)
        it (eff ctx idx)
        env (:env ctx)
        source-members (t/members env ty)
        members (mapv entry-positions source-members)
        indices (t/members env it)
        literal-indices (when (every? #(and (= :lit (:t %)) (number? (:val %))) indices)
                          (vec (distinct (map :val indices))))
        accesses-source? (or (nil? literal-indices)
                             (some #(or (nil? default-type) (not (neg? %)))
                                   (keep checked-int-index literal-indices)))
        bad-source (when accesses-source? (first (filter #(invalid-position-input? false %) members)))]
    (cond
      (= :mismatch (:status (t/sub-result env it (t/prim :number))))
      (do (when direct? (assignable! ctx index it (t/prim :number)))
          t/unknown)

      (some #{t/never} [ty it default-type]) t/never
      (and (::finished-builders ctx)
           (or (nil? default-type)
               (and (seq literal-indices)
                    (every? #(when-some [i (checked-int-index %)] (not (neg? i))) literal-indices)))
           (finished-builder? ctx c)) t/never

      :else
      (do
        (when bad-source
          (report! ctx c "TSP2345" (str "nth does not accept " (t/show bad-source))))
        (if literal-indices
          (t/with-assumption
           (infer-nth-positions ctx index members literal-indices default-type)
           (or (t/assumption ty) (t/assumption it)))
          (or (when-let [proved (read-indexed-position-ranges ctx 'clojure.core/nth c index it source-members default-type false)]
                (t/with-assumption proved (or (t/assumption ty) (t/assumption it))))
              (apply t/union (or default-type t/never)
                     (map (fn [m]
                            (cond (= :nil (:t m)) (or default-type t/nil-t)
                                  (and (= :coll (:t m)) (= 0 (second (length/bounds m)))) t/never
                                  :else (elem-type ctx m)))
                          members))))))))

(defmethod special 'nth [ctx node _]
  (let [[source index :as args] (args-of node)
        offset (when (and (= :list (:op source)) (= :num (:op index))
                          (integer? (:val index)) (proofs/stable-collection-callable? ctx 'clojure.core/nth))
                 (checked-int-index (:val index)))
        ctx (if (and offset (not (neg? offset))) (with-lazy-demand ctx source (inc offset)) ctx)
        inputs (mapv #(infer ctx %) args)]
    (if (#{2 3} (count args))
      (if (identical? node (::expected-lookup-failure ctx))
        t/never
        (checked-nth ctx args inputs true))
      (do (report! ctx node "TSP2554" (str "nth expects 2 or 3 arguments, got " (count args)))
          t/unknown))))

(defn- subvec-index-bounds [ctx index]
  (let [type (t/resolve-t (:env ctx) (eff ctx index))]
    (if (and (= :lit (:t type)) (number? (:val type)))
      (if-some [value (checked-int-index (:val type))]
        [value value]
        :overflow)
      (if-let [[lo hi] (fixed-integer-bounds ctx type)]
        (let [lower (max lo Integer/MIN_VALUE)
              upper (min hi Integer/MAX_VALUE)]
          (if (<= lower upper) [lower upper] :overflow))
        [0 nil]))))

(defn- subvec-member [ctx member [start-lo start-hi] end-bounds]
  (let [[size-lo size-hi] (length/bounds member)
        [end-lo end-hi] (or end-bounds [size-lo size-hi])
        [_ end-max] (length/intersect [[0 size-hi] [0 end-hi]])
        from (max 0 start-lo)]
    (when (and (or (nil? start-hi) (<= 0 start-hi))
               (or (nil? end-max) (<= (max from end-lo) end-max)))
      (let [items (:items member)
            lower (if start-hi (max 0 (-' end-lo start-hi)) 0)
            upper (when end-max (-' end-max from))]
        (cond
          (= 0 upper) (t/tuple [])
          (and items (= from start-hi) (= end-lo end-max))
          (t/tuple (subvec items from end-max))
          :else
          (let [element (if items
                          (apply t/union (subvec items from end-max))
                          (elem-type ctx member))]
            (length/with-bounds {:t :coll :kind :vector :of element} lower upper)))))))

(defn- subvec-result [ctx node [source start end :as inputs]]
  (let [fallback (t/prim :vector)]
    (if (and (#{2 3} (count inputs)) (not (:guards-disabled? ctx))
             (proofs/stable-proof-var? (:env ctx) 'clojure.core/subvec))
      (let [from (subvec-index-bounds ctx start)
            to (when end (subvec-index-bounds ctx end))
            result
            (if-let [overflow (cond (= :overflow from) 1 (= :overflow to) 2)]
              (let [at (if (= 'subvec (proofs/builtin-head ctx node)) (nth (args-of node) overflow node) node)]
                (report! ctx at "TSP330-02" "subvec index cannot be represented as a JVM int")
                t/never)
              (let [members (t/members (:env ctx) (eff ctx source))
                    vectors (if (every? vector-member? members) members [fallback])
                    slices (keep #(subvec-member ctx % from to) vectors)]
                (if (seq slices)
                  (apply t/union
                         (for [slice slices
                               :let [[lower upper] (length/bounds slice)]]
                           (cond-> slice
                             (pos? lower) (assoc :jvm-class "clojure.lang.APersistentVector$SubVector")
                             (= 0 upper) (assoc :jvm-class "clojure.lang.PersistentVector"))))
                  (do (report! ctx node "TSP330-02" "subvec range is out of bounds")
                      t/never))))]
        (t/with-assumption result (some t/assumption inputs)))
      fallback)))

(defmethod special 'subvec [ctx node _]
  (let [[inputs result] (core-call-result ctx node)]
    ;; An unproved direct call can still provide facts about its normal return.
    (if (= (t/prim :vector) result)
      (subvec-result ctx node inputs)
      result)))
