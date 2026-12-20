(in-ns 'typespec.check)

(defn- not-empty-result [ctx arg source operator]
  (let [source (eff ctx source)]
    (if (report-invalid-sequence-args! ctx operator [arg] [source])
      t/unknown
      (t/with-assumption
       (apply t/union
              (for [member (t/members (:env ctx) source)
                    :let [[lo hi] (if-let [entries (map-entry-sequence member)]
                                    (length/bounds entries)
                                    (if (= :map (:t member))
                                      [(count (:req member)) nil]
                                      (sequence-member-bounds member)))]]
                (cond
                  (= t/never member) t/never
                  (= 0 hi) t/nil-t
                  (pos? lo) member
                  (#{:coll :map-of} (:t member))
                  (t/union t/nil-t (length/with-bounds member 1 hi))
                  :else (t/union t/nil-t member))))
       (t/assumption source)))))

(defmethod special 'not-empty [ctx node _]
  (let [[arg :as args] (args-of node)]
    (if (= 1 (count args))
      (not-empty-result ctx arg (infer ctx arg) 'not-empty)
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "not-empty expects one argument")
          t/unknown))))

(defmethod special 'list [ctx node _]
  (constructed-list ctx (mapv #(infer ctx %) (args-of node))))

(defn- distinct-positions [items]
  (when (and items (every? #(#{:lit :nil} (:t %)) items))
    (second
     (reduce (fn [[seen result] item]
               (let [value (:val item)]
                 (if (contains? seen value)
                   [seen result]
                   [(conj seen value) (conj result item)])))
             [#{} []] items))))

(def ^:private dedupe-sentinel :clojure.core/none)

(defn- excludes-dedupe-sentinel? [env type]
  (= :mismatch (:status (t/sub-result env (t/lit dedupe-sentinel) type))))

(defn- dedupe-positions [items]
  (when (and items (every? #(#{:lit :nil} (:t %)) items))
    (second
     (reduce (fn [[prior result] item]
               [(:val item) (cond-> result (not= prior (:val item)) (conj item))])
             [dedupe-sentinel []] items))))

(defn- unique-sequence [ctx source kind]
  (t/with-assumption
   (apply t/union
          (for [member (t/members (:env ctx) source)]
            (if (= t/never member)
              t/never
              (let [member (or (map-entry-sequence member) member)
                    items (distinct-positions (:items member))
                    [lo hi] (sequence-member-bounds member)
                    lower (cond items (count items) (= :set (:kind member)) lo :else (min 1 lo))
                    upper (if items (count items) hi)
                    element (cond (= 0 upper) t/never
                                  items (apply t/union items)
                                  :else (member-element member))]
                (cond-> (length/with-bounds (if (= :set kind) (set-coll-of element) (coll-of kind element))
                                           lower upper)
                  (and (= :set kind) (or (literal-string-size member)
                                         (= "clojure.lang.PersistentVector" (:jvm-class member))))
                  (assoc :jvm-class "clojure.lang.PersistentHashSet")
                  (and (= :set kind) (= :set (:kind member)))
                  (preserve-set-implementation member)
                  (and items (= :seq kind)) (assoc :items items))))))
   (t/assumption source)))

(defn- distinct-result [ctx arg source]
  ;; distinct destructures the original input before calling seq.
  (if-let [bad (some #(when (or (unordered-collection? %)
                                (and (= :class (:t %)) (invalid-position-input? false %))) %)
                     (t/members (:env ctx) (eff ctx source)))]
    (do (report! ctx arg "TSP2345"
                 (str "distinct cannot read the first position from " (t/show bad)))
        t/unknown)
    (lazy-seq-shape (unique-sequence ctx source :seq))))

(defmethod special 'distinct [ctx node _]
  (if (empty? (args-of node))
    builtins/transducer-type
    (if-let [source (unary-sequence-source ctx node 'distinct)]
      (distinct-result ctx (first (args-of node)) source)
      t/unknown)))

(defn- distinct-predicate-result [ctx node types]
  (let [known (filter (fn [ty]
                        (let [value (:val ty)]
                          (and (#{:lit :nil} (:t ty))
                               (not (and (number? value) (Double/isNaN (double value)))))))
                      types)]
    (t/with-assumption
     (cond
       (empty? types) (do (report! ctx node "TSP2554" "distinct? expects at least one argument")
                          (t/prim :boolean))
       (some #{t/never} types) t/never
       (= 1 (count types)) (t/lit true)
       (and (next known) (not (apply distinct? (map :val known)))) (t/lit false)
       (= (count types) (count known)) (t/lit true)
       :else (t/prim :boolean))
     (some t/assumption types))))

(defmethod special 'distinct? [ctx node _]
  (distinct-predicate-result ctx node (mapv #(eff ctx (infer ctx %)) (args-of node))))

(defn- dedupe-result [ctx source]
  (t/with-assumption
   (apply t/union
          (for [member (t/members (:env ctx) (eff ctx source))
                :let [member (or (map-entry-sequence member) member)
                      [lo hi] (sequence-member-bounds member)
                      selected (dedupe-positions (:items member))
                      element (member-element member)
                      excludes-sentinel? (excludes-dedupe-sentinel? (:env ctx) element)]]
            (if (= t/never member)
              t/never
              (cond-> (length/with-bounds
                       (coll-of :seq (cond selected (apply t/union selected)
                                           (= 0 hi) t/never
                                           :else element))
                       (cond selected (count selected) excludes-sentinel? (min lo 1) :else 0)
                       (if selected (count selected) hi))
                selected (assoc :items selected)))))
   (t/assumption source)))

(defmethod special 'dedupe [ctx node _]
  (if (empty? (args-of node))
    builtins/transducer-type
    (if-let [source (unary-sequence-source ctx node 'dedupe)]
      (dedupe-result ctx source)
      t/unknown)))

(defn- set-result [ctx source]
  (unique-sequence ctx (eff ctx source) :set))

(defmethod special 'set [ctx node _]
  (if-let [source (unary-sequence-source ctx node 'set)]
    (set-result ctx source)
    t/unknown))

(defn- slice-limit [ctx amount]
  (let [value (:val (t/resolve-t (:env ctx) amount))]
    (when (number? value)
      (cond
        (not (pos? value)) 0
        (<= value 1) 1
        (integer? value) value))))

(defn- ceiling-sequence-limit [ctx amount]
  (or (slice-limit ctx amount)
      (let [value (:val (t/resolve-t (:env ctx) amount))]
        ;; A double below 2^52 still has room for fractional positions.
        (when (and (number? value) (< 0 value 4503599627370496))
          (let [whole (long value)]
            (if (< whole value) (inc whole) whole))))))

(defn- shared-drop-limit [ctx amount]
  ;; IDrop uses Math/ceil on a double, ordinary sequences repeatedly decrement.
  ;; A decimal can round across an integer or underflow to zero.
  (when-let [size (ceiling-sequence-limit ctx amount)]
    (let [raw (:val (t/resolve-t (:env ctx) amount))]
      (when (or (integer? raw) (not (pos? raw)) (== size (Math/ceil (double raw))))
        size))))

(defn- sequence-offset-bounds [ctx head amount]
  (when (and (not (:guards-disabled? ctx))
             (proofs/stable-proof-var? (:env ctx) (symbol "clojure.core" (name head))))
    (when-let [[lo hi] (fixed-integer-bounds ctx amount true)]
      ;; IDrop casts a positive offset to int, and splitv-at's transducer
      ;; decrements its offset even when it starts below zero.
      (when (<= Integer/MIN_VALUE lo hi Integer/MAX_VALUE)
        [(max 0 lo) (max 0 hi)]))))

(defn- bounded-sequence-cut [ctx source [lo hi] at-offset between-offsets]
  (let [members (t/members (:env ctx) source)
        alternatives (min 8 (quot map-path-budget (max 1 (count members))))]
    (apply t/union
           (for [member members
                 :let [maximum (second (sequence-member-bounds (or (map-entry-sequence member) member)))
                       lower (if maximum (min lo maximum) lo)
                       upper (if maximum (min hi maximum) hi)]]
             (cond
               (= lower upper) (at-offset member lower)
               (<= (inc' (-' upper lower)) alternatives)
               (apply t/union (map #(at-offset member %) (range lower (inc' upper))))
               :else (between-offsets member lower upper))))))

(defn- split-part-bounds [shortest longest]
  (length/with-bounds (cond-> (dissoc longest :items :prefix-items :entry-map)
                        (not= (:jvm-class shortest) (:jvm-class longest)) (dissoc :jvm-class)
                        (:items longest) (assoc :of (apply t/union (:items longest))))
                      (first (length/bounds shortest))
                      (second (length/bounds longest))))

(defn- check-sequence-slice [ctx node head [amount source] [n ty :as types] transform]
  (let [transducer? (#{'take 'drop} head)]
    (cond
      (and transducer? (= 1 (count types))) (if (= t/never n) t/never builtins/transducer-type)
      (not= 2 (count types))
      (do (report! ctx node "TSP2554" (str head (if transducer? " expects 1 or 2 arguments" " expects 2 arguments")))
          t/unknown)
      (some #{t/never} types) t/never
      (= :mismatch (:status (t/sub-result (:env ctx) n (t/prim :number))))
      (do (assignable! ctx amount n (t/prim :number)) t/unknown)
      :else
      (let [limit (if (= head 'take) (ceiling-sequence-limit ctx n) (shared-drop-limit ctx n))
            bounds (when (nil? limit) (sequence-offset-bounds ctx head n))]
        (if (and (= 'take head) (or (= 0 limit) (= [0 0] bounds)))
          (t/with-assumption (length/with-bounds (coll-of :seq t/never) 0 0)
                             (t/assumption n))
          (if-let [bad (invalid-seq-source ctx ty)]
            (do (report! ctx source "TSP2345" (str head " cannot sequence " (t/show bad))) t/unknown)
            (t/with-assumption (transform ty limit bounds) (or (t/assumption n) (t/assumption ty)))))))))

(defn- limited-sequence-member [from-end? source limit]
  (let [member (or (map-entry-sequence source) source)
        [lo hi] (sequence-member-bounds member)
        upper (if limit (if hi (min hi limit) limit) hi)
        prefix (when limit
                 (or (when-not from-end? (sequence-prefix-items member))
                     (when (literal-string-size member)
                       (string-prefix member (if from-end? (- hi upper) 0) upper false))))
        known-items (or (:items member) (when (and prefix (<= upper (count prefix))) prefix))
        items (when (and limit known-items)
                (if from-end?
                  (subvec known-items (- (count known-items) (int upper)))
                  (subvec known-items 0 (int upper))))
        element (cond (= 0 upper) t/never
                      items (apply t/union items)
                      :else (member-element member))
        lower (if limit (min lo limit) 0)]
    (cond-> (length/with-bounds (coll-of :seq element) lower upper)
      items (assoc :items items)
      (and prefix (nil? items)) (assoc :prefix-items prefix))))

(defn- seq-or-nil [result]
  (let [[lower upper] (length/bounds result)]
    (cond
      (= 0 upper) t/nil-t
      (pos? lower) result
      :else (t/union (length/with-bounds result 1 upper) t/nil-t))))

(defn- limited-sequence [ctx from-end? source limit]
  (apply t/union
         (for [member (t/members (:env ctx) source)]
           (cond-> (limited-sequence-member from-end? member limit) from-end? seq-or-nil))))

(defn- bounded-limited-sequence [ctx from-end? source bounds]
  (let [at-offset (partial limited-sequence-member from-end?)]
    (bounded-sequence-cut ctx source bounds
                          (fn [member offset] (cond-> (at-offset member offset) from-end? seq-or-nil))
                          (fn [member lo hi]
                            (cond-> (split-part-bounds (at-offset member lo) (at-offset member hi))
                              from-end? seq-or-nil)))))

(defn- skipped-sequence [ctx source limit nullable?]
  (if (some? limit)
    (sequence-tail ctx source limit nullable?)
    (apply t/union
           (for [member (t/members (:env ctx) source)
                 :let [member (or (map-entry-sequence member) member)
                       [_ hi] (sequence-member-bounds member)]]
             (cond
               (not nullable?) (length/with-bounds (coll-of :seq (if (= 0 hi) t/never (member-element member))) 0 hi)
               (= 0 hi) t/nil-t
               :else (t/union t/nil-t (length/with-bounds (coll-of :seq (member-element member)) 1 hi)))))))

(defn- bounded-sequence-tail [ctx source bounds nullable?]
  (bounded-sequence-cut ctx source bounds
                        (fn [member offset] (skipped-sequence ctx member offset nullable?))
                        (fn [member lo hi]
                          (cond-> (split-part-bounds (skipped-sequence ctx member hi false)
                                                     (skipped-sequence ctx member lo false))
                            nullable? seq-or-nil))))

(defn- nthrest-result [ctx node [source amount] types]
  (let [[ty n] types]
    (cond
      (not= 2 (count types))
      (do (report! ctx node "TSP2554" "nthrest expects two arguments") t/unknown)

      (some #{t/never} types) t/never

      (= :mismatch (:status (t/sub-result (:env ctx) n (t/prim :number))))
      (do (assignable! ctx amount n (t/prim :number)) t/unknown)

      :else
      (let [limit (shared-drop-limit ctx n)
            bounds (when (nil? limit) (sequence-offset-bounds ctx 'nthrest n))
            [lo hi] bounds
            raw (:val (t/resolve-t (:env ctx) n))
            positive? (if bounds (pos? lo) (and (number? raw) (pos? raw)))]
        (cond
          (or (= 0 limit) (= 0 hi)) (t/with-assumption ty (t/assumption n))
          (and (nil? bounds) (not positive?) (unsupported-sequence-member ctx ty)) ty
          (and (or (nil? bounds) positive?)
               (report-invalid-sequence-args! ctx 'nthrest [source] [ty])) t/unknown
          :else
          (let [tail (if bounds
                       (let [sequence-source (if positive?
                                               ty
                                               (apply t/union
                                                      (remove #(unsupported-sequence-member ctx %)
                                                              (t/members (:env ctx) ty))))]
                         (if (= t/never sequence-source)
                           t/never
                           (bounded-sequence-tail ctx sequence-source [(max 1 lo) hi] false)))
                       (skipped-sequence ctx ty limit false))]
            (t/with-assumption (cond->> tail (not positive?) (t/union ty))
                               (or (t/assumption n) (t/assumption ty)))))))))

(defmethod special 'nthrest [ctx node _]
  (let [args (args-of node)]
    (nthrest-result ctx node args (mapv #(eff ctx (infer ctx %)) args))))

(defn- nthnext-result [ctx node [source amount] types]
  (let [[ty n] types]
    (cond
      (not= 2 (count types))
      (do (report! ctx node "TSP2554" "nthnext expects two arguments") t/unknown)

      (some #{t/never} types) t/never
      (report-invalid-sequence-args! ctx 'nthnext [source] [ty]) t/unknown

      :else
      (let [members (map #(or (map-entry-sequence %) %) (t/members (:env ctx) ty))]
        (if (and (every? #(or (= :vector (:kind %))
                              (pos? (first (sequence-member-bounds %)))) members)
                 (= :mismatch (:status (t/sub-result (:env ctx) n (t/prim :number)))))
          (do (assignable! ctx amount n (t/prim :number)) t/unknown)
          (let [limit (shared-drop-limit ctx n)
                bounds (when (nil? limit) (sequence-offset-bounds ctx 'nthnext n))
                tail (if bounds
                       (bounded-sequence-tail ctx ty bounds true)
                       (skipped-sequence ctx ty limit true))]
            (t/with-assumption tail (or (t/assumption n) (t/assumption ty)))))))))

(defmethod special 'nthnext [ctx node _]
  (let [args (args-of node)]
    (nthnext-result ctx node args (mapv #(eff ctx (infer ctx %)) args))))

(defn- dropped-shape [member result]
  ;; Clojure delegates to IDrop, otherwise drop wraps the result in lazy-seq.
  (let [class-name (:jvm-class member)]
    (if (or (literal-string-size member) (= :hash (:map-storage member))
            (and class-name (when-let [^Class actual (t/load-class class-name)]
                              (not (.isAssignableFrom clojure.lang.IDrop actual)))))
      (lazy-seq-shape result)
      result)))

(defn- split-sequence-at [ctx prefix-kind member limit]
  (t/tuple [(cond-> (assoc (limited-sequence ctx false member limit) :kind prefix-kind)
              (= :vector prefix-kind) (dissoc :prefix-items))
            (dropped-shape member (skipped-sequence ctx member limit false))]))

(defn- split-sequence [ctx prefix-kind source limit bounds]
  (let [at-offset (partial split-sequence-at ctx prefix-kind)]
    (if bounds
      (bounded-sequence-cut ctx source bounds at-offset
                            (fn [member lo hi]
                              (let [[short-prefix long-tail] (:items (at-offset member lo))
                                    [long-prefix short-tail] (:items (at-offset member hi))]
                                (t/tuple [(split-part-bounds short-prefix long-prefix)
                                          (split-part-bounds short-tail long-tail)]))))
      (apply t/union (map #(at-offset % limit) (t/members (:env ctx) source))))))

(defn- sequence-slice-result [ctx node head args inputs]
  (let [result (check-sequence-slice
                ctx node head args inputs
                (fn [source limit bounds]
                  (case head
                    (take take-last) (if bounds
                                       (bounded-limited-sequence ctx (= head 'take-last) source bounds)
                                       (limited-sequence ctx (= head 'take-last) source limit))
                    drop (apply t/union
                                (for [member (t/members (:env ctx) source)]
                                  (dropped-shape member
                                                 (if bounds
                                                   (bounded-sequence-tail ctx member bounds false)
                                                   (skipped-sequence ctx member limit false)))))
                    (split-at splitv-at) (split-sequence ctx (if (= head 'split-at) :seq :vector) source limit bounds))))]
    (if (= 'take head)
      (cond-> (lazy-seq-shape result)
        (and (= :coll (:t result)) (proofs/stable-collection-callable? ctx 'clojure.core/cons))
        (assoc :seq-class "clojure.lang.Cons"))
      result)))

(doseq [head '[take drop take-last split-at splitv-at]]
  (defmethod special head [ctx node _]
    (let [args (args-of node)]
      (sequence-slice-result ctx node head args (mapv #(eff ctx (infer ctx %)) args)))))

(defn- ascending-range-length [start end step]
  (if (< start end)
    (inc' (quot (dec' (-' end start)) step))
    0))

(defn- ascending-range-bounds [[start-lo start-hi] [end-lo end-hi] [step-lo step-hi]]
  [(ascending-range-length start-hi end-lo step-hi)
   (ascending-range-length start-lo end-hi step-lo)])

(defn- promoting-range-shape [start end step]
  ;; Range keeps the original first element, then uses promoting addition.
  ;; Computing start + i * step would box the first value as BigInt for 1N.
  (cond
    (or (= start end) (and (not (zero? step)) (not= (< start end) (pos? step))))
    (assoc (t/tuple []) :kind :seq :jvm-class "clojure.lang.PersistentList$EmptyList")

    (zero? step)
    (assoc (length/with-bounds (coll-of :seq (t/lit start)) sequence-prefix-limit nil)
           :jvm-class "clojure.lang.Repeat"
           :prefix-items (vec (repeat sequence-prefix-limit (t/lit start))))

    :else
    (let [size (if (pos? step)
                 (ascending-range-length start end step)
                 (ascending-range-length end start (-' step)))
          exact? (<= size 32)
          items (mapv t/lit (take (if exact? (long size) sequence-prefix-limit)
                                   (iterate #(+' % step) start)))
          element (if (and exact? (every? #(int? (:val %)) items)) t/fixed-integer-type t/integer-type)
          shape {:t :coll :kind :seq :of element :jvm-class "clojure.lang.Range"}]
      (cond
        exact? (assoc shape :items items)
        (<= size Integer/MAX_VALUE) (length/with-bounds (assoc shape :prefix-items items) (long size) (long size))
        :else (length/with-bounds (assoc shape :prefix-items items) sequence-prefix-limit nil)))))

(defn- literal-bounded-range-result [ctx inputs fallback]
  (let [[start end step] (case (count inputs)
                           1 [(t/lit 0) (first inputs) (t/lit 1)]
                           2 (conj inputs (t/lit 1))
                           3 inputs
                           nil)
        env (:env ctx)
        limit (:val (when end (t/resolve-t env (eff ctx end))))
        ;; A small exclusive bound keeps even a promoted step past the bound from being emitted.
        result (if (and (number? limit) (<= -4503599627370496 limit 4503599627370496)
                        (every? #(t/sub? env (eff ctx %) t/fixed-integer-type) [start step]))
                 {:t :coll :of t/fixed-integer-type}
                 fallback)]
    (cond
      (empty? inputs) (assoc result :jvm-class "clojure.lang.Iterate")
      (and (every? #(and (integer? (:val %)) (not (:ambiguous-number-box? %))
                         (<= (.bitLength (biginteger (:val %))) 256)) inputs)
           (some #(not (int? (:val %))) inputs))
      (promoting-range-shape (:val start) limit (:val step))
      :else result)))

(defn- fixed-range-shape [ctx inputs]
  (let [[a b c] (mapv #(fixed-integer-bounds ctx %) inputs)
        [[start-lo start-hi :as start] [end-lo end-hi :as end] [step-lo step-hi :as step]]
        (case (count inputs)
          1 [[0 0] a [1 1]]
          2 [a b [1 1]]
          3 [a b c]
          nil)]
    (when (and start end step)
      (let [same-endpoint? (= start-lo start-hi end-lo end-hi)
            lengths (if same-endpoint?
                      [[0 0 nil]]
                      (cond-> []
                        (pos? step-hi)
                        (conj (conj (ascending-range-bounds start end [(max 1 step-lo) step-hi]) [start-lo end-hi]))
                        (neg? step-lo)
                        (conj (conj (ascending-range-bounds end start [(max 1 (-' step-hi)) (-' step-lo)])
                                    [(inc' end-lo) (inc' start-hi)]))
                        (<= step-lo 0 step-hi)
                        (conj [(if (or (< start-hi end-lo) (< end-hi start-lo)) 1 0) nil
                               [start-lo (inc' start-hi)]])))
            lower (apply min (map first lengths))
            upper (when (every? second lengths) (apply max (map second lengths)))]
        (when (or (nil? upper) (<= upper Integer/MAX_VALUE))
          (let [element (if (= 0 upper)
                          t/never
                          (let [bounds (map #(nth % 2) (remove #(= 0 (second %)) lengths))]
                            (assoc (t/fixed-int-range (apply min (map first bounds)) (apply max (map second bounds)))
                                   :java-boxed-class "java.lang.Long")))
                exact-items? (and upper (= lower upper) (<= upper 32)
                                  (= start-lo start-hi) (= end-lo end-hi) (= step-lo step-hi))]
            (cond
              (and (= 0 step-lo step-hi) (pos? lower))
              (assoc (length/with-bounds (coll-of :seq element) lower upper) :jvm-class "clojure.lang.Repeat")
              exact-items?
              (cond-> (assoc (t/tuple (mapv #(t/lit (long (+' start-lo (*' % step-lo)))) (range upper)) element)
                             :kind :seq)
                (zero? upper) (assoc :jvm-class "clojure.lang.PersistentList$EmptyList")
                (and (pos? upper) (every? #(instance? Long (:val %)) inputs))
                (assoc :jvm-class "clojure.lang.LongRange"))
              :else (length/with-bounds (coll-of :seq element) lower upper))))))))

(defn- repeated-sequence [element lower upper]
  (let [element (if (= 0 upper) t/never (dissoc element :fresh))
        shape (coll-of :seq element)
        result (cond-> (length/with-bounds shape lower upper)
                 (not= element (:of shape)) (assoc :seqable-element element))
        slots (min lower sequence-prefix-limit)]
    (if (pos? slots)
      (assoc result (if (= slots upper) :items :prefix-items) (vec (repeat slots element)))
      result)))

(defn- repeat-result [ctx amount types]
  (let [[n element] types
        env (:env ctx)
        value (:val (t/resolve-t env n))]
    (t/with-assumption
     (cond
       (some #{t/never} types) t/never
       (= 1 (count types)) (assoc (repeated-sequence n sequence-prefix-limit nil) :jvm-class "clojure.lang.Repeat")

       (= :mismatch (:status (t/sub-result env n (t/prim :number))))
       (do (assignable! ctx amount n (t/prim :number)) t/unknown)

       (number? value)
       (if-some [size (try (max 0 (long value)) (catch IllegalArgumentException _ nil))]
         (assoc (repeated-sequence element size size) :jvm-class
                (if (zero? size) "clojure.lang.PersistentList$EmptyList" "clojure.lang.Repeat"))
         (do (report! ctx amount "TSP2345" "repeat count cannot be converted to a Java long")
             t/never))

       :else
       (if-let [[lo hi] (when (and (not (:guards-disabled? ctx))
                                   (proofs/stable-proof-var? env 'clojure.core/repeat))
                          (fixed-integer-bounds ctx n true))]
         (repeated-sequence element (max 0 lo) (max 0 hi))
         (repeated-sequence element 0 nil)))
     (some t/assumption types))))

(defmethod special 'repeat [ctx node _]
  (let [args (args-of node)
        types (mapv #(eff ctx (infer ctx %)) args)]
    (if (#{1 2} (count types))
      (repeat-result ctx (first args) types)
      (do (report! ctx node "TSP2554" "repeat expects 1 or 2 arguments") t/unknown))))

(defn- taken-repetition-bounds [ctx operator n]
  ;; replicate and repeatedly use take, which rounds a positive fraction
  ;; up. The two-argument repeat instead coerces its count to a JVM long.
  (let [env (:env ctx)
        value (when n (:val (t/resolve-t env n)))]
    (or (when-let [size (when n (ceiling-sequence-limit ctx n))] [size size])
        (when (and n (not (:guards-disabled? ctx))
                   (proofs/stable-proof-var? env operator) (proofs/stable-proof-var? env 'clojure.core/take))
          (when-let [[lo hi] (fixed-integer-bounds ctx n true)]
            [(max 0 lo) (max 0 hi)]))
        [(cond (not n) sequence-prefix-limit (and (number? value) (pos? value)) 1 :else 0) nil])))

(defn- repeatedly-result [ctx n callback-result]
  (let [[lo hi] (taken-repetition-bounds ctx 'clojure.core/repeatedly n)
        unused? (= 0 hi)
        result (callback-result unused?)]
    (if (and unused? (= t/never result))
      t/never
      (t/with-assumption
       (length/with-bounds (coll-of :seq (if unused? t/never result)) lo hi)
       (or (t/assumption n) (t/assumption result))))))

(defmethod special 'repeatedly [ctx node _]
  (let [[amount f :as args] (args-of node)]
    (if-not (#{1 2} (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "repeatedly expects 1 or 2 arguments")
          t/unknown)
      (let [callback (or f amount)
            n (when f (eff ctx (infer ctx amount)))]
        (cond
          (= t/never n) (do (infer ctx callback) t/never)
          (and n (= :mismatch (:status (t/sub-result (:env ctx) n (t/prim :number)))))
          (do (infer ctx callback) (assignable! ctx amount n (t/prim :number)) t/unknown)

          :else
          (repeatedly-result
           ctx n
           (fn [unused?]
             (cond
               unused? (infer ctx callback)
               (#{:kw :map :set :vector} (:op callback))
               (do (infer ctx callback)
                   (report! ctx callback "TSP2554" "repeatedly calls its callback with no arguments")
                   t/unknown)
               :else (apply-fn-node ctx callback [])))))))))

(defn- bounded-count-result [ctx node [amount coll] types]
  (let [[n source] types]
    (cond
      (not= 2 (count types))
      (do (report! ctx node "TSP2554" "bounded-count expects two arguments") t/unknown)

      (some #{t/never} types) t/never
      (report-invalid-sequence-args! ctx 'bounded-count [coll] [source]) t/unknown

      :else
      (let [env (:env ctx)
            limit (ceiling-sequence-limit ctx n)
            members (t/members env source)
            shapes (mapv (fn [member]
                           [(guards/counted-status member)
                            (sequence-member-bounds (or (map-entry-sequence member) member))])
                         members)]
        (when (and (some (fn [[status [lo _]]] (and (= :uncounted status) (pos? lo))) shapes)
                   (= :mismatch (:status (t/sub-result env n (t/prim :number)))))
          (assignable! ctx amount n (t/prim :number)))
        (t/with-assumption
         (apply t/union
                (for [[status [lo hi]] shapes
                      :let [exact (when (= lo hi) hi)
                            clipped (cond
                                      (or (= 0 hi) (= 0 limit)) 0
                                      (and limit (>= lo limit)) limit
                                      (and exact limit) (min exact limit))]]
                  (case status
                    :counted (if (some? exact) (t/lit exact) (t/prim :int))
                    :uncounted (if (some? clipped) (t/lit clipped) (t/prim :int))
                    (if (and (some? exact) (some? clipped))
                      (t/union (t/lit exact) (t/lit clipped))
                      (t/prim :int)))))
         (or (t/assumption n) (t/assumption source)))))))
