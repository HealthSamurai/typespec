(in-ns 'typespec.check)

(defn- partition-count [size step]
  (when (some? size)
    (cond
      (zero? size) 0
      (and step (pos? step)) (inc (quot (dec size) step)))))

(defn- take-nth-member [member step positive?]
  (let [[lo hi] (sequence-member-bounds member)
        positions (or (:items member) (sequence-prefix-items member))
        first-item (or (first positions) (iterate-seed member))
        repeats? (and (= 0 step) (pos? lo) (not (:platform member)))
        lower (if repeats? sequence-prefix-limit (or (partition-count lo step) (min 1 lo)))
        upper (or (partition-count hi step) (when positive? hi))
        selected (cond
                   (and repeats? first-item) (vec (repeat sequence-prefix-limit first-item))
                   (and positions step (pos? step)) (into [] (take-nth step) positions)
                   first-item [first-item])
        items (when (and selected (= upper (count selected))) selected)
        element (cond
                  (= 0 upper) t/never
                  items (apply t/union items)
                  (and (= 0 step) first-item) first-item
                  :else (member-element member))]
    (cond-> (length/with-bounds (coll-of :seq element) lower upper)
      items (assoc :items items)
      (and selected (nil? items)) (assoc :prefix-items selected))))

(defn- take-nth-between [member minimum maximum]
  (let [[lo hi] (sequence-member-bounds member)
        lower (partition-count lo maximum)
        upper (partition-count hi (max 1 minimum))
        first-item (first (or (:items member) (sequence-prefix-items member)))
        selected (cond-> (length/with-bounds (coll-of :seq (if (= 0 upper) t/never (member-element member)))
                                            lower upper)
                   first-item (assoc :prefix-items [first-item]))]
    (if (zero? minimum)
      (t/union (take-nth-member member 0 false) selected)
      selected)))

(defn- take-nth-result [ctx node [amount coll] types]
  (let [[n source] types]
    (cond
      (not (#{1 2} (count types)))
      (do (report! ctx node "TSP2554" "take-nth expects 1 or 2 arguments") t/unknown)

      (some #{t/never} types) t/never
      (= 1 (count types)) builtins/transducer-type
      (report-invalid-sequence-args! ctx 'take-nth [coll] [source]) t/unknown

      :else
      (let [env (:env ctx)
            raw (:val (t/resolve-t env n))
            step (shared-drop-limit ctx n)
            bounds (when (nil? step) (sequence-offset-bounds ctx 'take-nth n))
            members (map #(or (map-entry-sequence %) %) (t/members env source))
            positive? (and (number? raw) (pos? raw))]
        (when (and (some #(not= 0 (second (sequence-member-bounds %))) members)
                   (= :mismatch (:status (t/sub-result env n (t/prim :number)))))
          (assignable! ctx amount n (t/prim :number)))
        (t/with-assumption
         (lazy-seq-shape
          (if bounds
            (bounded-sequence-cut
             ctx source bounds
             (fn [member stride]
               (take-nth-member (or (map-entry-sequence member) member) stride (pos? stride)))
             (fn [member lo hi] (take-nth-between (or (map-entry-sequence member) member) lo hi)))
            (apply t/union (map #(take-nth-member % step positive?) members))))
         (or (t/assumption n) (t/assumption source)))))))

(defn- fixed-partitions [items size step]
  (when (and items (some? size) step (pos? step))
    (let [count-items (count items)
          width (min count-items (max 0 size))]
      (when (<= (* (max 1 width) (partition-count count-items step)) map-path-budget)
        (mapv #(subvec items (int %) (int (min count-items (+' % width)))) (range 0 count-items step))))))

(defn- partition-chunk [kind items]
  (let [chunk (assoc (t/tuple items) :kind kind)]
    (if (= :seq kind) (lazy-seq-shape chunk) chunk)))

(defn- partition-prefix [kind member size step]
  (when (and size (pos? size) step (pos? step))
    (when-let [items (sequence-prefix-items member)]
      (when (<= size (count items))
        (mapv (fn [start]
                (partition-chunk kind (subvec items (int start) (int (+ start size)))))
              (range 0 (inc (- (count items) size)) step))))))

(defn- partition-all-type [chunk-kind ctx source size step _ [[size-lower size-upper] [step-lower step-upper]]]
  (let [width (or size size-upper)]
    (t/with-assumption
     (apply t/union
            (for [type (t/members (:env ctx) source)
                  :let [entries (map-entry-sequence type)
                        member (or entries type)
                        bounds (sequence-member-bounds type)
                        [lo hi] (if entries (length/intersect [bounds (length/bounds entries)]) bounds)
                        minimum (or (partition-count lo (or step-upper step)) (min 1 lo))
                        maximum (partition-count hi (or step-lower step))
                        positions (some->> (fixed-partitions (:items member) size step)
                                           (mapv (partial partition-chunk chunk-kind)))
                        prefix (when-not positions (partition-prefix chunk-kind member size step))
                        positions (or positions (when (= maximum (count prefix)) prefix))
                        chunk (cond
                                (= 0 hi) t/never
                                positions (apply t/union positions)
                                (and width (not (pos? width))) (length/with-bounds (coll-of chunk-kind t/never) 0 0)
                                :else (length/with-bounds (coll-of chunk-kind (elem-type ctx member))
                                                          (if (or width size-lower) 1 0)
                                                          (cond (and width hi) (min width hi) width width :else hi)))]]
              (cond-> (length/with-bounds (coll-of :seq (if (= :seq chunk-kind) (lazy-seq-shape chunk) chunk))
                                         minimum maximum)
                positions (assoc :items positions)
                (and prefix (nil? positions)) (assoc :prefix-items prefix))))
     (t/assumption source))))

(defn- full-partition-count [length size step]
  (cond
    (and size (neg? size)) 0
    (or (= 0 length) (and length size (< length size))) 0
    (and length size) (partition-count (inc' (-' length (max 1 size))) step)))

(defn- complete-partition-count [length size step padded?]
  (let [full (full-partition-count length size step)]
    (cond
      (not padded?) full
      (or (nil? length) (nil? full)) nil
      (zero? length) 0
      (or (zero? full) (< (*' full step) length)) (inc' full)
      :else full)))

(defn- padded-partition-chunk [kind ctx items size pad]
  (let [needed (max 0 (-' size (count items)))]
    (apply t/union
           (for [extra (t/members (:env ctx) (limited-sequence ctx false pad needed))
                 :let [[lo hi] (length/bounds extra)]]
             (if (or (= 0 hi) (:items extra))
               (partition-chunk kind (into items (:items extra)))
               (let [chunk (length/with-bounds (coll-of kind (apply t/union (:of extra) items))
                                               (+' (count items) lo) (some-> hi (+' (count items))))]
                 (if (= :seq kind) (lazy-seq-shape chunk) chunk)))))))

(defn- complete-partition-type [head kind ctx source size step padding [[width-lower width-upper] [step-lower step-upper]]]
  (let [{pad :type pad-node :node} padding
        bad-pad (when padding (invalid-seq-source ctx pad))]
    (t/with-assumption
     (apply t/union
            (for [type (t/members (:env ctx) source)]
              (let [member (or (map-entry-sequence type) type)
                    member-bounds (sequence-member-bounds member)
                    [lo hi] (if width-lower
                              (length/intersect [(sequence-member-bounds type) member-bounds])
                              member-bounds)
                    minimum (or (complete-partition-count lo (or size width-upper) (or step step-upper) padding)
                                (if (and (pos? lo) (or padding (and size (<= 0 size lo)))) 1 0))
                    maximum (complete-partition-count hi (or size width-lower) (or step step-lower) padding)
                    full-count (full-partition-count hi size step)
                    exact-count? (and (= lo hi) maximum full-count)
                    pad-possible? (and padding (or (not exact-count?) (> maximum full-count)))
                    bad-padding? (and bad-pad exact-count? pad-possible? size (pos? size))
                    positions (when-let [groups (fixed-partitions (:items member) size step)]
                                (let [[full incomplete] (split-with #(= size (count %)) groups)]
                                  (cond-> (mapv (partial partition-chunk kind) full)
                                    (and padding (seq incomplete))
                                    (conj (if bad-padding?
                                            t/unknown
                                            (padded-partition-chunk kind ctx (first incomplete) size pad))))))
                    prefix (when-not positions (partition-prefix kind member size step))
                    positions (or positions (when (= maximum (count prefix)) prefix))
                    width (some-> size (max 0))
                    element (cond-> (member-element member)
                              pad-possible? (t/union (elem-type ctx pad)))
                    chunk (cond
                            (= 0 maximum) t/never
                            positions (apply t/union positions)
                            (= 0 width) (length/with-bounds (coll-of kind t/never) 0 0)
                            width (length/with-bounds (coll-of kind element)
                                                      (if pad-possible? 1 width) width)
                            width-lower (length/with-bounds (coll-of kind element) width-lower
                                                            (min width-upper (or hi width-upper)))
                            :else (coll-of kind element))]
                (when bad-padding?
                  (report! ctx pad-node "TSP2345" (str head " cannot sequence padding " (t/show bad-pad))))
                (cond-> (length/with-bounds (coll-of :seq (if (= :seq kind) (lazy-seq-shape chunk) chunk)) minimum maximum)
                  positions (assoc :items positions)
                  (and prefix (nil? positions)) (assoc :prefix-items prefix)))))
     (or (t/assumption source) (t/assumption pad)))))

(defn- positive-partition-bounds [ctx size-type step-type size step]
  (let [size-bounds (if size [size size] (fixed-integer-bounds ctx size-type true))
        step-bounds (if step-type
                      (if step [step step] (fixed-integer-bounds ctx step-type true))
                      size-bounds)
        positive? (fn [[lo hi]] (and lo (<= 1 lo hi Integer/MAX_VALUE)))]
    (when (and (positive? size-bounds) (positive? step-bounds))
      [size-bounds step-bounds])))

(defn- bounded-partition-type [ctx source partition-type shared-step?
                               [[size-lo size-hi] [step-lo step-hi] :as bounds]]
  (let [size-count (inc' (-' size-hi size-lo))
        choices (if shared-step? size-count (*' size-count (inc' (-' step-hi step-lo))))
        budget (min 8 (quot map-path-budget (max 1 (bounded-count map-path-budget (t/members (:env ctx) source)))))]
    (if (<= choices budget)
      (let [sizes (range size-lo (inc' size-hi))
            pairs (if shared-step?
                    (map #(vector % %) sizes)
                    (for [n sizes, stride (range step-lo (inc' step-hi))] [n stride]))]
        (apply t/union (map (fn [[n stride]] (partition-type ctx source n stride nil nil)) pairs)))
      (partition-type ctx source nil nil nil bounds))))

(defn- checked-partitions [ctx node head transducer? partition-type args types]
  (let [[n step-or-coll] args
        arity (count args)]
    (cond
      (not ((if transducer? #{1 2 3} #{2 3 4}) arity))
      (do (report! ctx node "TSP2554" (str head " expects " (if transducer? "1, 2 or 3" "2, 3 or 4") " arguments"))
          t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [env (:env ctx)
            value (fn [ty]
                    (let [v (:val (t/resolve-t env ty))]
                      (when (integer? v) v)))]
        (assignable! ctx n (first types) (t/prim :number))
        (when (<= 3 arity)
          (assignable! ctx step-or-coll (second types) (t/prim :number)))
        (if (= 1 arity)
          builtins/transducer-type
          (let [source (eff ctx (peek types))
                size (value (first types))
                step (if (<= 3 arity) (value (second types)) size)
                padding (when (= 4 arity) {:node (nth args 2) :type (nth types 2)})]
            (if-let [invalid (invalid-seq-source ctx source)]
              (do (report! ctx (last args) "TSP2345" (str head " cannot sequence " (t/show invalid)))
                  t/unknown)
              (t/with-assumption
               (if-let [bounds (when (and (nil? padding) (or (nil? size) (nil? step))
                                          (not (:guards-disabled? ctx))
                                          (proofs/stable-proof-var? env (symbol "clojure.core" (name head))))
                                 (positive-partition-bounds ctx (first types)
                                                            (when (= 3 arity) (second types)) size step))]
                 (bounded-partition-type ctx source partition-type (= 2 arity) bounds)
                 ;; A positive width still guarantees nonempty emitted groups when
                 ;; the stride is unknown or the width exceeds the enumeration range.
                 (let [lower (when (and transducer? (nil? size) (not (:guards-disabled? ctx))
                                        (proofs/stable-proof-var? env (symbol "clojure.core" (name head))))
                               (first (fixed-integer-bounds ctx (first types))))]
                   (partition-type ctx source size step padding
                                   (when (and lower (pos? lower)) [[lower nil] nil]))))
               (some t/assumption types)))))))))

(defn- partition-call [ctx node head args types]
  (let [kind (if (#{'partition 'partition-all} head) :seq :vector)
        transducer? (builtins/partition-all-head? head)
        result (if transducer? (partial partition-all-type kind) (partial complete-partition-type head kind))]
    (lazy-seq-shape (checked-partitions ctx node head transducer? result args types))))

(doseq [head builtins/partition-heads]
  (defmethod special head [ctx node _]
    (let [args (args-of node)]
      (partition-call ctx node head args (mapv #(infer ctx %) args)))))

(defn- interposed-length [size]
  (when (some? size)
    (if (zero? size) 0 (dec' (*' 2 size)))))

(defn- interposed-element [element separator upper]
  (cond
    (or (= 0 upper) (= t/never separator)) t/never
    (= 1 upper) element
    :else (t/union element separator)))

(defn- interposed-prefix [member element separator size]
  (let [prefix (sequence-prefix-items member)]
    (mapv (fn [index]
            (if (even? index)
              (get prefix (quot index 2) element)
              separator))
          (range (min sequence-prefix-limit size)))))

(defn- interpose-result [ctx node [_ coll] types]
  (let [[separator-type source] types]
    (cond
      (not (#{1 2} (count types)))
      (do (report! ctx node "TSP2554" "interpose expects 1 or 2 arguments") t/unknown)

      (some #{t/never} types) t/never
      (nil? coll) builtins/transducer-type

      :else
      (if-let [invalid (invalid-seq-source ctx source)]
        (do (report! ctx coll "TSP2345" (str "interpose cannot sequence " (t/show invalid))) t/unknown)
        (let [separator (dissoc separator-type :fresh)]
          (t/with-assumption
           (apply t/union
                  (for [member (t/members (:env ctx) source)
                        :let [element (elem-type ctx member)
                              [lo hi] (if (= t/never element) [0 0] (sequence-member-bounds member))
                              lower (interposed-length lo)
                              upper (interposed-length hi)
                              positions (when-let [items (:items member)]
                                          (vec (interpose separator items)))
                              prefix (when (and (nil? positions) (pos? lower) (not (:platform member)))
                                       (interposed-prefix member element separator lower))
                              items (or positions (when (= upper (count prefix)) prefix))
                              output (interposed-element element separator-type hi)]]
                    (lazy-seq-shape
                     (cond-> (length/with-bounds (coll-of :seq output) lower upper)
                       items (assoc :items items)
                       (and prefix (nil? items)) (assoc :prefix-items prefix)))))
           (t/assumption source)))))))

(defn- last-position-type [ctx member unbounded-result]
  (let [[lo hi] (sequence-member-bounds member)
        element (elem-type ctx member)
        items (or (:items member) (:java-list-items member))]
    (cond
      (or (= 0 hi) (= t/never element)) t/nil-t
      items (peek items)
      (and (pos? lo) (= lo hi)) (or (sequence-prefix-item member (dec hi)) element)
      (pos? lo) element
      (nil? hi) (unbounded-result element)
      :else (t/union element t/nil-t))))

(defn- stack-members [ctx site source operation]
  ;; A general seq may be a list. Reject only known incompatible inputs.
  (let [invalid? (fn [member]
                   (or (#{:map :map-of} (:t member))
                       (= :set (:kind member))
                       (#{:string :int :double :number :boolean :keyword :symbol :uuid :inst :map :set}
                        (:name (if (= :lit (:t member)) (t/lit-prim (:val member)) member)))
                       (#{"clojure.lang.LazySeq" "clojure.lang.LongRange" "clojure.lang.Range"
                          "clojure.lang.PersistentVector$ChunkedSeq" "clojure.lang.Cons"}
                        (:jvm-class member))))
        {bad true valid false} (group-by (comp boolean invalid?) (t/members (:env ctx) source))]
    (when (seq bad)
      (report! ctx site "TSP2345" (str operation " expects a stack, got " (t/show (first bad)))))
    valid))

(defn- peek-result [ctx node args types]
  (let [source (first types)]
    (if (not= 1 (count types))
      (do (report! ctx node "TSP2554" "peek expects 1 argument") t/unknown)
      (t/with-assumption
       (apply t/union
              (for [member (stack-members ctx (first args) source "peek")]
                (cond
                  (#{:nil :never} (:t member)) member
                  (vector-member? member) (last-position-type ctx member #(t/union % t/nil-t))
                  (and (:items member) (literal-list? member)) (get (:items member) 0 t/nil-t)
                  :else (indexed (elem-type ctx member)))))
       (t/assumption source)))))

(defmethod special 'peek [ctx node _]
  (let [args (args-of node)]
    (peek-result ctx node args (mapv #(eff ctx (infer ctx %)) args))))

(defn- last-sequence-result [ctx node source]
  (let [source (eff ctx source)]
    (if (report-invalid-sequence-args! ctx 'last [node] [source])
      t/unknown
      (t/with-assumption
       (apply t/union
              (for [member (t/members (:env ctx) source)]
                (if (#{:nil :never} (:t member))
                  member
                  (last-position-type ctx member indexed))))
       (t/assumption source)))))

(defmethod special 'last [ctx node _]
  (let [args (args-of node)
        [source :as types] (mapv #(infer ctx %) args)]
    (if (= 1 (count types))
      (last-sequence-result ctx (first args) source)
      (do (report! ctx node "TSP2554" "last expects 1 argument") t/unknown))))

(defn- trim-tail-type [ctx kind member n]
  (let [element (elem-type ctx member)
        [lo hi] (if (= t/never element) [0 0] (sequence-member-bounds member))
        minimum (if n (max 0 (-' lo n)) 0)
        maximum (if (and n hi) (max 0 (-' hi n)) hi)
        prefix (when (pos? minimum)
                 (when-let [known (or (sequence-prefix-items member)
                                      (string-prefix member 0 minimum false))]
                   (subvec known 0 (int (min minimum (count known))))))
        items (if (and n (:items member))
                (subvec (:items member) 0 (int maximum))
                (when (= maximum (count prefix)) prefix))
        output (cond (= 0 maximum) t/never
                     items (apply t/union items)
                     :else element)]
    (cond-> (length/with-bounds (coll-of kind output) minimum maximum)
      items (assoc :items items)
      (and prefix (nil? items)) (assoc :prefix-items prefix))))

(defn- butlast-result [ctx node args types]
  (let [source (first types)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "butlast expects 1 argument") t/unknown)

      (report-invalid-sequence-args! ctx 'butlast args types) t/unknown

      :else
      (t/with-assumption
       (apply t/union
              (for [member (t/members (:env ctx) source)]
                (if (= :never (:t member))
                  t/never
                  (let [prefix (assoc (trim-tail-type ctx :seq member 1)
                                      :jvm-class "clojure.lang.PersistentVector$ChunkedSeq")
                        [lo hi] (length/bounds prefix)]
                    (cond
                      (= 0 hi) t/nil-t
                      (pos? lo) prefix
                      :else (let [first-item (first (sequence-prefix-items member))]
                              (t/union (cond-> (length/with-bounds prefix 1 hi)
                                         first-item (assoc :prefix-items [first-item]))
                                       t/nil-t)))))))
       (t/assumption source)))))

(defmethod special 'butlast [ctx node _]
  (let [args (args-of node)]
    (butlast-result ctx node args (mapv #(eff ctx (infer ctx %)) args))))

(defn- pop-result [ctx node source]
  (let [source (eff ctx source)
        members (stack-members ctx node source "pop")
        empty-list? #(= "clojure.lang.PersistentList$EmptyList" (:jvm-class %))
        empty-vector? #(and (vector-member? %) (= 0 (second (length/bounds %))))]
    (when (some empty-list? members)
      (report! ctx node "TSP330-02" "pop cannot remove from an empty list"))
    (when (some empty-vector? members)
      (report! ctx node "TSP330-02"
               (if (every? empty-vector? members) "pop cannot remove from an empty vector"
                   "pop may receive an empty vector")))
    (t/with-assumption
     (apply t/union
            (for [member members]
              (cond
                (#{:nil :never} (:t member)) member
                (or (empty-vector? member) (empty-list? member)) t/never
                (and (literal-list? member) (seq (:items member)))
                (list-value-type ctx (vec (rest (:items member))))
                (vector-member? member) (edited-vector (trim-tail-type ctx :vector member 1) member)
                :else t/unknown)))
     (t/assumption source))))

(defmethod special 'pop [ctx node _]
  (let [[source :as args] (args-of node)
        types (mapv #(infer ctx %) args)]
    (if (= 1 (count types))
      (pop-result ctx source (first types))
      (do (report! ctx node "TSP2554" "pop expects 1 argument") t/unknown))))

(defn- drop-last-result [ctx node [n-node coll :as args] types]
  (let [source (peek types)]
    (cond
      (not (#{1 2} (count args)))
      (do (report! ctx node "TSP2554" "drop-last expects 1 or 2 arguments") t/unknown)

      (some #{t/never} types) t/never

      :else
      (let [amount (if coll (:val (t/resolve-t (:env ctx) (first types))) 1)
            n (when (integer? amount) (max 0 amount))
            bounds (when (and coll (nil? n))
                     (sequence-offset-bounds ctx 'drop-last (first types)))]
        (when coll
          (assignable! ctx n-node (first types) (t/prim :number)))
        (if-let [invalid (invalid-seq-source ctx source)]
          (do (report! ctx (peek args) "TSP2345" (str "drop-last cannot sequence " (t/show invalid))) t/unknown)
          (t/with-assumption
           (if bounds
             (bounded-sequence-cut ctx source bounds
                                   #(trim-tail-type ctx :seq %1 %2)
                                   (fn [member lo hi]
                                     (let [shortest (trim-tail-type ctx :seq member hi)
                                           longest (trim-tail-type ctx :seq member lo)
                                           prefix (or (:items shortest) (:prefix-items shortest))]
                                       (cond-> (split-part-bounds shortest longest)
                                         (seq prefix) (assoc :prefix-items (append-sequence-prefix [] prefix))))))
             (apply t/union
                    (map #(trim-tail-type ctx :seq % n) (t/members (:env ctx) source))))
           (or (t/assumption source) (when (and coll (or n bounds)) (t/assumption (first types))))))))))

(defmethod special 'drop-last [ctx node _]
  (let [args (args-of node)]
    (drop-last-result ctx node args (mapv #(eff ctx (infer ctx %)) args))))
