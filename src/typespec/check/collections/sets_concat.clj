(in-ns 'typespec.check)

(defn- check-map-relation [ctx node head result]
  (let [[coll selector :as args] (args-of node)
        [source keys :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 2 (count args))
      (do (report! ctx node "TSP2554" (str head " expects two arguments")) t/unknown)

      (some #{t/never} types) t/never
      (report-invalid-sequence-args! ctx head [coll] [source]) t/unknown
      :else
      (let [{:keys [upper] :as shape} (sequence-summary ctx source)]
        (if (and (not= 0 upper)
                 (report-invalid-sequence-args! ctx head [selector] [keys]))
          t/unknown
          (t/with-assumption (result shape selector keys) (some t/assumption types)))))))

(defn- projected-relation-rows [ctx rows selector keys]
  (if-let [paths (fixed-map-key-sequences ctx selector keys literal-map-key-type?)]
    (apply t/union
           (for [row (t/members (:env ctx) rows)
                 path paths]
             (project-map-keys ctx row path)))
    t/unknown))

(defmethod special 'clojure.set/project [ctx node _]
  (check-map-relation
   ctx node 'project
   (fn [{:keys [element lower upper]} selector keys]
     (length/with-bounds
      (coll-of :set (if (= 0 upper) t/never (projected-relation-rows ctx element selector keys)))
      (min 1 lower) upper))))

(defmethod special 'clojure.set/rename [ctx node _]
  (check-map-relation
   ctx node 'rename
   (fn [{:keys [element lower upper]} _ mapping]
     (let [env (:env ctx)
           renames (known-renames env (t/resolve-t env mapping))
           rows (cond
                  (= 0 upper) t/never
                  renames (apply t/union
                                 (map #(rename-map-fields ctx % renames) (t/members env element)))
                  :else t/unknown)]
       (length/with-bounds (coll-of :set rows) (min 1 lower) upper)))))

(defmethod special 'clojure.set/index [ctx node _]
  (check-map-relation
   ctx node 'index
   (fn [{:keys [element lower upper]} selector keys]
     (if (= 0 upper)
       empty-map-shape
       (length/with-bounds
        {:t :map-of :k (projected-relation-rows ctx element selector keys)
         :v (length/with-bounds (coll-of :set element) 1 upper)}
        (min 1 lower) upper)))))

(defn- set-union-result [ctx args types]
  (let [env (:env ctx)]
    (cond
      (empty? types) (length/with-bounds (coll-of :set t/never) 0 0)
      (some #{t/never} types) t/never
      (= 1 (count types)) (first types)
      (report-invalid-sequence-args! ctx 'union args types) t/unknown
      :else
      (let [members (mapcat #(t/members env %) types)]
        (if (every? #(or (= t/nil-t %) (spread-set-target? [%])) members)
          (let [parts (mapv #(sequence-summary ctx %) types)
                lo (apply max (map :lower parts))
                bounds (map :upper parts)
                hi (when (every? some? bounds) (apply +' bounds))
                element (apply t/union (map :element parts))
                set-type (length/with-bounds (coll-of :set element) lo hi)
                ;; Binary union uses its first argument when the counts tie.
                nil-candidates (if (= 2 (count types)) (t/members env (first types)) members)]
            (t/with-assumption
             (cond
               (= 0 hi) (if (= 2 (count types)) (first types) (peek types))
               (and (zero? lo) (some #{t/nil-t} nil-candidates)) (t/union set-type t/nil-t)
               :else set-type)
             (some t/assumption types)))
          t/unknown)))))

(defmethod special 'clojure.set/union [ctx node _]
  (let [args (args-of node)]
    (set-union-result ctx args (mapv #(eff ctx (infer ctx %)) args))))

(defn- literal-set-input [node]
  (if (and (= :nil (:op node)) (literal-node? node))
    {:value nil}
    (when-let [values (literal-set-members node)]
      (when-not (some #(and (float? %) (Double/isNaN (double %))) values)
        {:value (set values)}))))

(defn- literal-set-overlap [operation args]
  (let [inputs (mapv literal-set-input args)]
    (when (every? some? inputs)
      (if-some [values (apply operation (map :value inputs))]
        (let [size (count values)]
          (length/with-bounds {:t :coll :kind :set :of (apply t/union (map literal-type values))} size size))
        t/nil-t))))

(defn- set-intersection-type [members upper]
  (let [bases (filter #(or (nil? upper) (<= (first (sequence-member-bounds %)) upper)) members)
        sets (remove #(= :nil (:t %)) bases)
        element (if (= 0 upper) t/never (apply t/union (map member-element sets)))]
    (t/union (if (seq sets) (length/with-bounds (coll-of :set element) 0 upper) t/never)
             (if (some #(= :nil (:t %)) bases) t/nil-t t/never))))

(defn- set-difference-type [members removal-limit]
  (if (= 0 removal-limit)
    (apply t/union members)
    (apply t/union
           (for [member members
                 :let [[lower upper] (sequence-member-bounds member)]]
             (if (= :nil (:t member))
               member
               (preserve-set-implementation
                (length/with-bounds (coll-of :set (if (= 0 upper) t/never (member-element member)))
                                    (if removal-limit (max 0 (-' lower removal-limit)) 0)
                                    upper)
                member))))))

(defn- disj-result [ctx node [source & removals]]
  (if (proofs/stable-collection-callable? ctx 'clojure.core/disj)
    (let [env (:env ctx)
          source (eff ctx source)
          members (t/read-members env source)
          set-type (t/prim :set)]
      (if (every? #(or (= :nil (:t %)) (set-type? %)
                       (and (= :class (:t %)) (t/sub? env % set-type))) members)
        (t/with-assumption
         (set-difference-type members (when-not (::representative-spread? ctx) (count removals)))
         (or (t/assumption source) (some t/assumption removals)))
        (let [expected (t/union t/nil-t set-type)]
          (when (= :mismatch (:status (t/sub-result env source expected)))
            (assignable! ctx node source expected))
          (if (= :unknown (:t source)) source t/unknown))))
    t/unknown))

(defn- set-overlap-result [ctx node head args types]
  (let [types (mapv #(eff ctx %) types)]
    (cond
      (empty? types) (do (report! ctx node "TSP2554" (str head " expects at least one argument")) t/unknown)
      (some #{t/never} types) t/never
      (:guards-disabled? ctx) t/unknown
      (= 1 (count types)) (first types)
      (report-invalid-sequence-args! ctx head args types) t/unknown
      :else
      (let [members (mapv #(t/members (:env ctx) %) types)
            all-members (mapcat identity members)]
        (if (every? #(or (= :nil (:t %)) (set-type? %)) all-members)
          (t/with-assumption
           (or (literal-set-overlap (case head intersection set/intersection difference set/difference) args)
               (let [upper-bounds (map #(:upper (sequence-summary ctx %)) types)]
                 (case head
                   intersection (set-intersection-type all-members
                                                       (when-let [known (seq (keep identity upper-bounds))]
                                                         (apply min known)))
                   difference (let [removals (next upper-bounds)]
                                (set-difference-type (first members)
                                                     (when (every? some? removals) (apply +' removals)))))))
           (some t/assumption types))
          t/unknown)))))

(defn- check-set-overlap [ctx node head]
  (let [args (args-of node)]
    (set-overlap-result ctx node head args (mapv #(infer ctx %) args))))

(defmethod special 'clojure.set/intersection [ctx node _]
  (check-set-overlap ctx node 'intersection))

(defmethod special 'clojure.set/difference [ctx node _]
  (check-set-overlap ctx node 'difference))

(defn- random-sample-mode [ctx ty]
  (let [probability (:val (t/resolve-t (:env ctx) ty))]
    (when (number? probability)
      (cond
        (not (pos? probability)) :none
        (>= probability 1) :all))))

(defn- random-sample-result [ctx node [probability coll] [p source :as types]]
  (cond
    (not (#{1 2} (count types)))
    (do (report! ctx node "TSP2554" "random-sample expects 1 or 2 arguments") t/unknown)

    (some #{t/never} types) t/never
    (= 1 (count types)) builtins/transducer-type
    (report-invalid-sequence-args! ctx 'random-sample [coll] [source]) t/unknown

    :else
    (let [normalized (apply t/union (map #(or (map-entry-sequence %) %) (t/members (:env ctx) source)))
          {:keys [element upper]} (sequence-summary ctx normalized)
          mode (random-sample-mode ctx p)]
      (when (and (not= 0 upper)
                 (= :mismatch (:status (t/sub-result (:env ctx) p (t/prim :number)))))
        (assignable! ctx probability p (t/prim :number)))
      (t/with-assumption
       (cond
         (or (= 0 upper) (= :none mode)) (length/with-bounds (coll-of :seq t/never) 0 0)
         (= :all mode) (sequence-tail ctx source 0 false)
         :else (length/with-bounds (coll-of :seq element) 0 upper))
       (or (t/assumption p) (t/assumption source))))))

(defmethod special 'random-sample [ctx node _]
  (let [args (args-of node)]
    (random-sample-result ctx node args (mapv #(eff ctx (infer ctx %)) args))))

(defn- direct-repeat-element [ctx node source]
  (let [head (first (:children node))]
    (when (and (= 'repeat (proofs/builtin-head ctx node))
               (= 'clojure.core/repeat (proofs/guard-symbol ctx head))
               (= 2 (count (:children node)))
               (empty? (:directives head)) (not (env/raw-tag-node head))
               (not (env/raw-tag-node node))
               (= :coll (:t source)) (not (:platform source)))
      (member-element source))))

(defn- interleaved-positions [sources parts repeat-elements size]
  (let [width (count sources)
        columns (mapv (fn [index source part]
                        [(or (:items source) (sequence-prefix-items source))
                         (or (get repeat-elements index) (:element part))])
                      (range width) sources parts)]
    (mapv (fn [offset]
            (let [[items fallback] (nth columns (rem offset width))]
              (get items (quot offset width) fallback)))
          (range size))))

(defn- interleave-result [ctx _ args sources]
  (cond
    (empty? sources) (length/with-bounds (coll-of :seq t/never) 0 0)
    (some #{t/never} sources) t/never
    (report-invalid-sequence-args! ctx 'interleave args sources) t/unknown

    :else
    (let [normalized (mapv #(apply t/union (map (fn [m] (or (map-entry-sequence m) m))
                                              (t/members (:env ctx) %)))
                           sources)
          parts (mapv #(sequence-summary ctx %) normalized)
          repeat-elements (when (and (not (:guards-disabled? ctx))
                                     (proofs/stable-proof-var? (:env ctx) 'clojure.core/repeat)
                                     (proofs/stable-proof-var? (:env ctx) 'clojure.core/interleave))
                            (mapv #(direct-repeat-element ctx %1 %2) args sources))
          non-repeats (keep-indexed #(when-not (get repeat-elements %1) %2) parts)
          row-parts (or (seq non-repeats) parts)
          row-lower (apply min (map :lower row-parts))
          width (count sources)
          lo (*' width row-lower)
          hi (when-let [limits (seq (keep :upper row-parts))] (*' width (apply min limits)))
          positions (mapv :items normalized)
          fixed-sources? (every? some? positions)
          known-size (when-not fixed-sources?
                       (cond
                         (and (= lo hi) (<= lo map-path-budget) (some some? repeat-elements)) lo
                         (and (pos? lo) (not-any? :platform normalized)) (min lo sequence-prefix-limit)))
          known (when known-size (interleaved-positions normalized parts repeat-elements known-size))
          items (if fixed-sources?
                  (vec (apply interleave positions))
                  (when (= hi known-size) known))
          element (cond
                    (= 0 hi) t/never
                    items (apply t/union items)
                    :else (apply t/union (map :element parts)))]
      (t/with-assumption
       (lazy-seq-shape
        (cond-> (length/with-bounds (coll-of :seq element) lo hi)
          items (assoc :items items)
          (and known (nil? items)) (assoc :prefix-items known)))
       (some t/assumption sources)))))

(defn- cycle-result [ctx source]
  (t/with-assumption
   (apply t/union
          (for [member (t/members (:env ctx) (eff ctx source))
                :let [member (or (map-entry-sequence member) member)
                      [lo hi] (sequence-member-bounds member)
                      nonempty? (and (pos? lo) (not (:platform member)))
                      items (when nonempty? (ordered-reduction-items member))
                      prefix (when nonempty?
                               (if (seq items)
                                 (into [] (take sequence-prefix-limit) (cycle items))
                                 (sequence-prefix-items member)))]]
            (cond
              (= t/never member) t/never
              (= 0 hi) (assoc (length/with-bounds (coll-of :seq t/never) 0 0)
                              :jvm-class "clojure.lang.PersistentList$EmptyList")
              :else (cond-> (length/with-bounds (coll-of :seq (member-element member))
                                                (if nonempty? (max lo sequence-prefix-limit) lo) nil)
                      nonempty? (assoc :jvm-class "clojure.lang.Cycle")
                      prefix (assoc :prefix-items prefix)))))
   (t/assumption source)))

(defmethod special 'cycle [ctx node _]
  (if-let [source (unary-sequence-source ctx node 'cycle)]
    (cycle-result ctx source)
    t/unknown))

(doseq [[head result] {'bounded-count bounded-count-result 'take-nth take-nth-result
                       'interpose interpose-result 'interleave interleave-result}]
  (defmethod special head [ctx node _]
    (let [args (args-of node)]
      (result ctx node args (mapv #(eff ctx (infer ctx %)) args)))))

(declare ^:private mapped-transducer-items ^:private exact-runtime-literal?)

(defn- positional-partition-by [ctx f source callback]
  (let [items (:items (t/resolve-t (:env ctx) source))]
    (when (and (seq items) (<= (count items) map-path-budget))
      (when-let [keys (cond
                        (and callback (= callback (get builtins/collection-callable-types 'clojure.core/identity))
                             (proofs/stable-collection-callable? ctx 'clojure.core/identity))
                        items
                        (and (= :lit (:t callback)) (keyword? (:val callback)) (not (t/assumption callback)))
                        (mapped-transducer-items ctx 'partition-by {:op :kw :val (:val callback)
                                                                    :synthetic true :pos (:pos f)} items)
                        (not (:synthetic f)) (mapped-transducer-items ctx 'partition-by f items))]
        (when (every? exact-runtime-literal? keys)
          (let [groups (partition-by (comp :val second) (map vector items keys))]
            (mapv (fn [group]
                    (assoc (t/tuple (mapv first group)) :kind :seq :jvm-class "clojure.lang.Cons"))
                  groups)))))))

(defn- partition-by-result [ctx [f coll] [callback input :as inputs]]
  (let [source (eff ctx (if inputs input (infer ctx coll)))]
    (cond
      (or (= t/never source) (= t/never callback)) (do (when-not inputs (infer ctx f)) t/never)
      (report-invalid-sequence-args! ctx 'partition-by [coll] [source])
      (do (when-not inputs (infer ctx f)) t/unknown)
      :else
      (let [{:keys [lower upper element]} (sequence-summary ctx source)
            group (if (= 0 upper)
                    (do (when-not inputs (infer ctx f)) t/never)
                    (do (if inputs
                          (invoke-spread-callback ctx f callback [element])
                          (apply-fn-node ctx f [element]))
                        (length/with-bounds (coll-of :seq element) 1 upper)))
            groups (when (pos? lower) (positional-partition-by ctx f source callback))
            shape (if groups
                    (assoc (t/tuple groups) :kind :seq)
                    (length/with-bounds (coll-of :seq group) (min 1 lower) upper))]
        (t/with-assumption (lazy-seq-shape shape) (t/assumption source))))))

(defmethod special 'partition-by [ctx node _]
  (let [args (args-of node)]
    (case (count args)
      1 (if (= t/never (infer ctx (first args))) t/never builtins/transducer-type)
      2 (partition-by-result ctx args nil)
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "partition-by expects 1 or 2 arguments")
          t/unknown))))

(defn- concatenated-layouts [ctx sources parts upper]
  (when (and upper (<= 1 upper map-path-budget))
    (let [limit (min 8 (quot map-path-budget upper))]
      (reduce (fn [layouts [source part]]
                (if (= 0 (:upper part))
                  layouts
                  (if-let [items (ordered-reduction-items source)]
                    (mapv #(into % items) layouts)
                    (let [choices (mapv (fn [member]
                                          (when-not (t/assumption member)
                                            (or (ordered-reduction-items member)
                                                (when (= 0 (second (sequence-member-bounds member))) []))))
                                        (take (inc limit) (t/members (:env ctx) source)))]
                      (if (and (<= 1 (* (count layouts) (count choices)) limit)
                               (every? some? choices))
                        (into [] (for [layout layouts, items choices] (into layout items)))
                        (reduced nil))))))
              [[]] (map vector sources parts)))))

(defn- concatenated-prefix [ctx sources parts]
  (loop [remaining (seq (map vector sources parts)), prefix []]
    (if-let [[source {:keys [upper]}] (first remaining)]
      (if (= 0 upper)
        (recur (next remaining) prefix)
        (let [member (t/resolve-t (:env ctx) source)
              items (ordered-reduction-items member)
              known (when-not (or (:platform member) (t/assumption member))
                      (or items (sequence-prefix-items member)))
              prefix (append-sequence-prefix prefix known)]
          (if (and items known (< (count prefix) sequence-prefix-limit))
            (recur (next remaining) prefix)
            (not-empty prefix))))
      (not-empty prefix))))

(defn- concatenated-sequences [ctx sources]
  (let [element-type (fn [ctx member]
                       (or (when-let [items (not-empty (:items member))]
                             (when (<= (count items) 16)
                               (let [domain (apply t/union items)]
                                 (when (finite-literal-type? domain keyword?) domain))))
                           (elem-type ctx member)))
        parts (mapv #(sequence-summary ctx % element-type) sources)
        element (apply t/union (map :element parts))
        lower (reduce +' 0 (map :lower parts))
        upper (when (every? :upper parts) (reduce +' 0 (map :upper parts)))
        ordered? (and (not (::representative-spread? ctx))
                      (not (:guards-disabled? ctx))
                      (not-any? t/assumption sources))
        layouts (when ordered? (concatenated-layouts ctx sources parts upper))
        output (cond-> (lazy-seq-shape (coll-of :seq element))
                 (finite-literal-type? element keyword?) (assoc :of (dissoc element :fresh)))]
    (t/with-assumption
     (if layouts
       (apply t/union (map (fn [items]
                            (let [size (count items)]
                              (assoc (length/with-bounds output size size) :items items)))
                          layouts))
       (let [prefix (when (and ordered? (pos? lower)) (concatenated-prefix ctx sources parts))]
         (cond-> (length/with-bounds output lower upper)
           prefix (assoc :prefix-items prefix))))
     (some t/assumption sources))))

(defn- checked-concat [ctx nodes types]
  (let [sources (mapv #(eff ctx %) types)]
    (cond
      (some #{t/never} sources) t/never
      (report-invalid-sequence-args! ctx 'concat nodes sources) t/unknown
      :else (concatenated-sequences ctx sources))))

(defn- concatenated-spread [ctx nodes inputs tail tail-type members]
  (let [prefix (checked-concat ctx nodes inputs)]
    (if (#{:unknown :never} (:t prefix))
      prefix
      (t/with-assumption
       (apply t/union
              (for [outer members
                    :let [{source :element lo :lower hi :upper} (sequence-summary ctx outer)]]
                (cond
                  (= 0 hi) prefix
                  (report-invalid-sequence-args! ctx 'concat [tail] [source]) t/unknown
                  (not-every? spread-seqable? (t/members (:env ctx) source)) t/unknown
                  :else
                  (let [{:keys [element lower upper]} (sequence-summary ctx source)
                        maximum (cond (= 0 upper) 0 (and hi upper) (*' hi upper))
                        suffix (length/with-bounds (coll-of :seq element) (*' lo lower) maximum)]
                    (concatenated-sequences ctx [prefix suffix])))))
       (t/assumption tail-type)))))

(defmethod special 'concat [ctx node _]
  (let [args (args-of node)]
    (checked-concat ctx args (mapv #(infer ctx %) args))))

(defn- flatten-kind [member]
  (case (:t member)
    :coll (case (:kind member)
            (:vector :sequential) :sequence
            :set :leaf
            (if-let [cls (some-> (:jvm-class member) t/load-class)]
              (if (.isAssignableFrom clojure.lang.Sequential cls) :sequence :maybe-sequence)
              :maybe-sequence))
    :prim (case (:name member)
            :vector :sequence
            (:seq :coll) :maybe-sequence
            :leaf)
    :class (if-let [^Class cls (t/load-class (:name member))]
             (cond
               (.isAssignableFrom clojure.lang.Sequential cls) :sequence
               (or (.isArray cls) (Modifier/isFinal (.getModifiers cls))) :leaf
               :else :unknown)
             :unknown)
    (:nil :lit :map :map-of :atom) :leaf
    :unknown))

(defn- flattened-sequence [ctx source]
  (let [env (:env ctx)
        budget (volatile! 256)
        empty-result (length/with-bounds (coll-of :seq t/never) 0 0)
        unknown-result (coll-of :seq t/unknown)]
    (letfn [(children [member depth]
              (if-let [items (:items member)]
                (case (count items)
                  0 empty-result
                  1 (walk (nth items 0) false depth)
                  (concatenated-sequences ctx (mapv #(walk % false depth) items)))
                (let [[lo hi] (length/bounds member)]
                  (if (= 0 hi)
                    empty-result
                    (let [{:keys [element lower upper]} (sequence-summary ctx (walk (or (:of member) t/unknown) false depth))
                          maximum (cond
                                    (= 0 upper) 0
                                    (and hi upper) (*' hi upper))]
                      (length/with-bounds (coll-of :seq element) (*' lo lower) maximum))))))
            (walk [ty root? depth]
              (let [members (vec (take (inc @budget) (t/members env (eff ctx ty))))]
                (if (or (> depth 32) (neg? (vswap! budget - (count members))))
                  unknown-result
                  (t/with-assumption
                   (apply t/union
                          (for [member members]
                            (case (flatten-kind member)
                              :sequence (children member (inc depth))
                              :maybe-sequence (if root?
                                                (t/union empty-result (children member (inc depth)))
                                                unknown-result)
                              :leaf (if root?
                                      empty-result
                                      (cond-> (assoc (coll-of :seq member)
                                                    :items [member] :min-count 1 :max-count 1)
                                        (finite-literal-type? member keyword?)
                                        (assoc :of (dissoc member :fresh))))
                              unknown-result)))
                   (t/assumption ty)))))]
      (walk source true 0))))

(defmethod special 'flatten [ctx node _]
  (let [args (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "flatten expects one argument") t/unknown)

      (= t/never source) t/never

      :else (lazy-seq-shape (flattened-sequence ctx source)))))
