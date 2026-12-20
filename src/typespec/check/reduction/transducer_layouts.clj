(in-ns 'typespec.check)

(defn- transducer-element [ctx ty]
  (t/with-assumption
   (apply t/union
          (for [member (t/members (:env ctx) ty)]
            (or (:of (map-entry-sequence member))
                (if (= :map (:t member)) (t/prim :vector) (member-element member)))))
   (t/assumption ty)))

(defn- transducer-output
  ([element upper] (transducer-output element 0 upper))
  ([element lower upper]
   (if (or (= t/never element) (= 0 upper))
     {:element t/never :lower 0 :upper 0}
     {:element element :lower lower :upper upper})))

(defn- positional-transducer-output [items assumption]
  (let [size (count items)]
    (assoc (transducer-output (t/with-assumption (apply t/union items) assumption) size size)
           :items items)))

(defn- same-position-type? [left right]
  (or (identical? left right) (t/same-plain-literal-type? left right)))

(defn- same-transducer-layout? [left right]
  (let [size (count left)]
    (and (= size (count right))
         (loop [i 0]
           (or (= i size)
               (and (same-position-type? (nth left i) (nth right i))
                    (recur (inc i))))))))

(defn- transducer-layout-output
  ([layouts assumption] (transducer-layout-output layouts assumption nil))
  ([layouts assumption limit]
   (when-let [unique (reduce (fn [known layout]
                               (cond
                                 (some #(same-transducer-layout? % layout) known) known
                                 (and limit (= (count known) limit)) (reduced nil)
                                 :else (conj known layout)))
                             [] layouts)]
     (if (next unique)
       (let [sizes (mapv count unique)
             element (t/with-assumption (apply t/union (into [] cat unique)) assumption)]
         (assoc (transducer-output element (apply min sizes) (apply max sizes)) :layouts unique))
       (positional-transducer-output (first unique) assumption)))))

(defn- selected-transducer-layout-output [layouts element summarize]
  (when-let [{:keys [kept lower upper]}
             (reduce (fn [{:keys [kept lower upper]} layout]
                       (let [budget (if kept (- transducer-position-limit (count kept)) 0)]
                         (if-let [{minimum :lower maximum :upper items :items choices :layouts} (summarize layout budget)]
                           (let [emitted (if items [items] choices)]
                             {:kept (when (and kept emitted (<= (count emitted) budget)) (into kept emitted))
                              :lower (min (or lower minimum) minimum)
                              :upper (when (and upper maximum) (max upper maximum))})
                           (reduced nil))))
                     {:kept [] :upper 0} layouts)]
    (if kept
      (transducer-layout-output kept (t/assumption element))
      (transducer-output element lower upper))))

(defn- slice-transducer-items [take? items limit]
  (let [offset (int (min (count items) limit))]
    (if take? (subvec items 0 offset) (subvec items offset))))

(defn- stride-transducer-items [items step]
  (into [] (take-nth (max 1 step)) items))

(defn- bounded-transducer-output [items layouts lower upper select assumption]
  (when (some? upper)
    (if (and items (= lower upper))
      (positional-transducer-output (select items lower) assumption)
      (when-let [inputs (or layouts (when items [items]))]
        ;; Counts and strides at or above a layout's size select the same positions.
        (let [cuts (mapv (fn [layout]
                           (let [size (count layout)] [(int (min size lower)) (int (min size upper))]))
                         inputs)
              candidates (reduce + (map (fn [[lo hi]] (inc (- hi lo))) cuts))]
          (when (or (<= candidates transducer-position-limit)
                    ;; Coalesce repeated slices only when the search is bounded by small inputs.
                    (and (<= (count inputs) transducer-position-limit)
                         (every? #(<= (count %) transducer-position-limit) inputs)))
            (transducer-layout-output
             (for [[layout [lo hi]] (map vector inputs cuts), offset (range lo (inc hi))]
               (select layout offset))
             assumption transducer-position-limit)))))))

(defn- transducer-bounds [ctx source]
  (let [bounds (for [member (t/members (:env ctx) source)
                     :let [[lower upper] (case (:t member)
                                           :never [0 0]
                                           :map (length/bounds (t/map-length member))
                                           (sequence-member-bounds member))]]
                 [(if (:platform member) 0 lower) upper])
        upper (when (every? (comp some? second) bounds) (apply max 0 (map second bounds)))]
    [(if (:platform source) 0 (apply min (map first bounds))) upper]))

(defn- transducer-layouts-within-budget? [layouts]
  (and (seq layouts) (<= (count layouts) transducer-position-limit)
       (<= (reduce + (map count layouts)) (* 2 transducer-position-limit))))

(defn- transducer-readable-items [member]
  (or (ordered-reduction-items member)
      (when (and (= :class (:t member)) (= "clojure.core.Eduction" (:name member)) (not (:platform member)))
        (:items member))))

(defn- transducer-member-layout [member]
  (when-not (or (:platform member) (t/assumption member))
    (if-let [items (transducer-readable-items member)]
      (vec items)
      (when (or (= :nil (:t member))
                (and (= :coll (:t member)) (#{:vector :seq :sequential} (:kind member))
                     (= 0 (second (sequence-member-bounds member)))))
        []))))

(defn- transducer-source-layouts [source members]
  (when (and (not (:platform source)) (not (t/assumption source))
             (<= (bounded-count (inc transducer-position-limit) members) transducer-position-limit))
    (let [layouts (mapv transducer-member-layout members)]
      (when (and (every? #(and % (<= (count %) transducer-position-limit)) layouts)
                 (transducer-layouts-within-budget? layouts))
        layouts))))

(defn- transducer-source-members [ctx source]
  (when (and (not (:guards-disabled? ctx)) (not (:platform source)) (not (t/assumption source)))
    (t/members (:env ctx) (eff ctx source))))

(defn- transducer-source-items [ctx source]
  (let [members (transducer-source-members ctx source)]
    (when-not (next members) (transducer-readable-items (first members)))))

(defn- transducer-source-positions [ctx source]
  (let [members (transducer-source-members ctx source)]
    (if (next members)
      (when-let [layouts (transducer-source-layouts source members)]
        {:layouts layouts})
      (when-let [items (transducer-readable-items (first members))]
        {:source-items (vec items)}))))

(defn- transducer-source [ctx node source & [track-source-items?]]
  (let [[lower upper] (transducer-bounds ctx source)
        source-id (callback-source-id ctx node)
        {:keys [source-items layouts]} (when track-source-items? (transducer-source-positions ctx source))]
    (cond-> (transducer-output (transducer-element ctx source) lower (or upper (list-expression-length ctx node)))
      source-id (assoc ::source-id source-id)
      layouts (assoc :layouts layouts)
      (and source-items (<= (count source-items) transducer-position-limit)) (assoc :source-items source-items))))

(defn- flattened-transducer-items [ctx groups]
  (reduce (fn [items group]
            (let [group (t/resolve-t (:env ctx) (eff ctx group))
                  part (if (= t/nil-t group) [] (ordered-reduction-items group))]
              (if (and part (<= (+ (count items) (count part)) transducer-position-limit))
                (into items part)
                (reduced nil))))
          [] groups))

(defn- flatten-group-summary [ctx group]
  (let [members (t/members (assoc (:env ctx) :strict-nil true) group)
        parts (when (<= (bounded-count (inc transducer-position-limit) members) transducer-position-limit)
                (mapv #(if (= :nil (:t %)) [] (ordered-reduction-items %)) members))]
    (if (and (seq parts) (every? some? parts))
      (let [sizes (map count parts)]
        [(apply min sizes) (apply max sizes) parts])
      (let [[lower upper] (transducer-bounds ctx (eff ctx group))]
        [lower upper (when (= 0 upper) [[]])]))))

(defn- flattened-layout-summary [summarize groups budget]
  (reduce (fn [{:keys [lower upper layouts]} group]
            (let [[group-lower group-upper parts] (summarize group)
                  maximum (when (and upper group-upper) (+' upper group-upper))]
              {:lower (+' lower group-lower)
               :upper maximum
               :layouts (when (and layouts parts maximum (<= maximum transducer-position-limit)
                                   (<= (* (count layouts) (count parts)) budget))
                          (into [] (for [layout layouts, part parts] (into layout part))))}))
          {:lower 0 :upper 0 :layouts (when (pos? budget) [[]])}
          groups))

(defn- flattened-layout-output [ctx element layouts]
  (let [^IdentityHashMap summaries (IdentityHashMap.)
        summarize (fn [group]
                    (or (.get summaries group)
                        (let [summary (flatten-group-summary ctx group)]
                          (.put summaries group summary)
                          summary)))]
    (selected-transducer-layout-output layouts element (partial flattened-layout-summary summarize))))

(defn- flatten-transducer-output [ctx node message {:keys [element lower upper items layouts] :or {lower 0}}]
  (let [precise? (and (:transducer-unwrapped-initial? ctx) (not (t/assumption element)))
        groups (when (and precise? (not-any? t/assumption items)) items)
        layouts (when (and precise? layouts (not-any? t/assumption (mapcat identity layouts))) layouts)
        group (eff ctx (if groups (apply t/union groups) element))]
    (if-let [bad (unsupported-sequence-member ctx group)]
      (do (report! ctx node "TSP2345" (str message (t/show bad)))
          (transducer-output t/unknown nil))
      (or (when-let [items (when groups (flattened-transducer-items ctx groups))]
            (positional-transducer-output items (t/assumption group)))
          (let [element (transducer-element ctx group)]
            (if-let [layouts (or layouts (when groups [groups]))]
              (flattened-layout-output ctx element layouts)
              (let [[group-lower group-upper] (transducer-bounds ctx group)]
                (transducer-output element (*' lower group-lower)
                                   (when (and upper group-upper) (*' upper group-upper))))))))))

(defn- predicate-truth-possible? [ctx ret part truthy?]
  (and (not= t/never part)
       (not= t/never (truth-part (:env ctx) (t/allow-platform-nil ret) truthy?))))

(defn- cached-predicate-parts [split truthy?]
  (let [^IdentityHashMap parts (IdentityHashMap.)]
    (fn [item]
      (or (.get parts item)
          (let [choices (predicate-position-parts split truthy? item)]
            (.put parts item choices)
            choices)))))

(defn- while-layout-plan [select items]
  (loop [index 0, prefix [], stops []]
    (if-some [item (get items index)]
      (let [[accepted rejected] (select item)]
        (when-not (or (and (= t/never accepted) (= t/never rejected))
                      (some t/assumption [item accepted rejected]))
          (let [stops (cond-> stops (not= t/never rejected) (conj [index rejected]))
                tested (inc index)]
            (if (= t/never accepted)
              {:items items :prefix prefix :stops stops :tested tested}
              (recur tested (conj prefix accepted) stops)))))
      {:items items :prefix prefix :stops (conj stops [index nil]) :tested index})))

(defn- while-layout-selection [take? {:keys [items prefix stops]} budget]
  (let [size (count items)
        earliest (ffirst stops)
        latest (first (peek stops))]
    (cond-> {:lower (if take? earliest (- size latest))
             :upper (if take? latest (- size earliest))}
      (<= (count stops) budget)
      (assoc :layouts (mapv (fn [[index rejected]]
                              (if take?
                                (subvec prefix 0 index)
                                (cond-> (subvec items index)
                                  rejected (assoc 0 rejected))))
                            stops)))))

(defn- predicate-transducer-result [ctx head f input {:keys [element lower layouts] :or {lower 0}}]
  (let [while? (#{'take-while 'drop-while} head)
        track-layouts? (and (seq layouts) (not (t/assumption element)) (not (:guards-disabled? ctx)))
        prepared-split (when (and track-layouts? while?
                                  (<= (reduce + (map count layouts)) map-path-budget))
                         (filter-splitter ctx f))
        plans (when prepared-split
                (let [select (cached-predicate-parts prepared-split true)
                      plans (mapv (partial while-layout-plan select) layouts)]
                  (when (every? some? plans) plans)))
        ;; The first rejection is tested, even when everything after it is unreachable.
        input (if (some (fn [{:keys [items tested]}] (< tested (count items))) plans)
                (apply t/union (mapcat (fn [{:keys [items tested]}] (subvec items 0 tested)) plans))
                input)
        before-diags (when track-layouts? (some-> *diags* deref count))
        before-trust (when track-layouts? (some-> *trust* deref))
        [ret yes no split] (apply-predicate ctx f input true prepared-split)
        env (:env ctx)
        truthy? (contains? #{'filter 'take-while} head)
        [pass skip] (if truthy? [yes no] [no yes])
        emitted (cond
                  (not (predicate-truth-possible? ctx ret pass truthy?)) t/never
                  ;; Once dropping ends, later inputs pass without a predicate call.
                  (= 'drop-while head) element
                  :else pass)
        operator (symbol "clojure.core" (name head))
        dependencies (cond-> [operator]
                       (= 'remove head) (conj 'clojure.core/filter 'clojure.core/complement))
        predicate (proofs/guard-symbol ctx f)
        all-emitted? (and (pos? lower) (not= t/never emitted)
                          (not (:guards-disabled? ctx))
                          (not-any? t/assumption [ret pass skip])
                          (every? #(proofs/stable-proof-var? env %) dependencies)
                          (or (nil? predicate) (proofs/stable-proof-var? env predicate))
                          (not (predicate-truth-possible? ctx ret skip (not truthy?))))
        positioned (when (and track-layouts? (not= t/never ret) (or while? (not= t/never emitted))
                              (not-any? t/assumption [ret pass skip])
                              (or (nil? predicate) (proofs/stable-proof-var? env predicate))
                              (= before-diags (some-> *diags* deref count))
                              (= before-trust (some-> *trust* deref)))
                     (let [ret (t/allow-platform-nil ret)
                           always? (= t/never (truth-part env ret (not truthy?)))
                           never? (= t/never (truth-part env ret truthy?))]
                       (cond
                         (and while? never?) (positional-transducer-output [] nil)
                         always? (transducer-layout-output layouts nil)
                         plans (selected-transducer-layout-output plans (if (and truthy? (not= t/never pass)) pass element)
                                                                  (partial while-layout-selection (= 'take-while head)))
                         (and (not while?) split)
                         (selected-transducer-layout-output layouts emitted
                                                            (partial filtered-position-summary
                                                                     (cached-predicate-parts split truthy?))))))]
    [emitted (if all-emitted? lower 0) positioned]))

(defn- partition-group-minimum [lower upper capacity]
  (let [lower (max 1 lower)]
    (cond
      (zero? capacity) lower
      (and upper (= (partition-count lower capacity) (partition-count upper capacity)))
      (inc (rem (dec lower) capacity))
      :else 1)))

(defn- partition-transducer-items [items capacity]
  ;; A zero-capacity buffer flushes its entire input at completion.
  (let [width (if (zero? capacity) (max 1 (count items)) capacity)]
    (some->> (fixed-partitions items width width) (mapv t/tuple))))

(defn- partition-all-transducer-output [ctx head size {:keys [element lower upper items layouts] :or {lower 0}}]
  (let [amount (infer ctx size)
        env (:env ctx)
        value (:val (t/resolve-t env (eff ctx amount)))
        capacity (when (number? value)
                   (try
                     (Math/toIntExact (long value))
                     (catch ArithmeticException _ nil)
                     (catch IllegalArgumentException _ nil)))
        [capacity-lower capacity-upper]
        (if (some? capacity)
          [capacity capacity]
          (when (and (not (:guards-disabled? ctx))
                     (proofs/stable-proof-var? env 'clojure.core/partition-all))
            (fixed-integer-bounds ctx amount true)))]
    (assignable! ctx size amount (t/prim :number))
    (cond
      (and (number? value) (or (nil? capacity) (neg? capacity)))
      (do (report! ctx size "TSP2345" (str head " size must convert to a nonnegative Java int"))
          (transducer-output t/never 0))

      (or (= t/never amount) (= t/never element)) (transducer-output t/never 0)

      (and capacity-lower (<= 0 capacity-lower capacity-upper Integer/MAX_VALUE))
      (let [exact-capacity? (= capacity-lower capacity-upper)
            assumption (or (t/assumption amount) (t/assumption element))
            unwrapped-initial? (:transducer-unwrapped-initial? ctx)
            positioned (when (and (not assumption) unwrapped-initial?)
                         (if (and items exact-capacity?)
                           (when-let [groups (partition-transducer-items items capacity-lower)]
                             (positional-transducer-output groups nil))
                           (when (and upper (<= upper transducer-position-limit))
                             (bounded-transducer-output items layouts capacity-lower capacity-upper
                                                        partition-transducer-items nil))))
            zero-possible? (zero? capacity-lower)
            group-upper (if zero-possible? upper (min capacity-upper (or upper capacity-upper)))
            ;; A caller's already wrapped init can stop the source while a group is buffered.
            group-lower (if (and unwrapped-initial?
                                 (or exact-capacity? (and upper (<= upper capacity-lower))))
                          (partition-group-minimum lower upper capacity-lower)
                          1)
            groups-lower (if zero-possible? (min 1 lower) (partition-count lower capacity-upper))
            groups-upper (if (zero? capacity-upper) 1 (partition-count upper (max 1 capacity-lower)))
            group (length/with-bounds (coll-of :vector element) group-lower group-upper)]
        (or positioned (transducer-output (t/with-assumption group assumption) groups-lower groups-upper)))

      :else
      (transducer-output (length/with-bounds (coll-of :vector element) 1 upper) upper))))
