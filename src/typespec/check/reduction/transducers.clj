(in-ns 'typespec.check)

(defn- stable-transducer-root? [ctx sym]
  (and sym (not (:guards-disabled? ctx)) (proofs/stable-proof-var? (:env ctx) sym)))

(def ^:private cat-transducer-dependencies
  '[clojure.core/cat clojure.core/reduce clojure.core/preserving-reduced clojure.core/reduced
    clojure.core.protocols/coll-reduce])

(defn- cat-transducer? [ctx node]
  (and (= 'clojure.core/cat (proofs/guard-symbol ctx node))
       (= 'cat (t/core-name (:file ctx) (:val node)))
       (empty? (:directives node)) (not (env/tag-node node))
       (every? #(stable-transducer-root? ctx %) cat-transducer-dependencies)))

(defn- identity-transducer? [ctx node]
  (and (= 'clojure.core/identity (proofs/guard-symbol ctx node))
       (empty? (:directives node)) (not (env/tag-node node))
       (stable-transducer-root? ctx 'clojure.core/identity)))

(defn- transducer-head [ctx node]
  (let [callee (first (:children node))
        operator (proofs/guard-symbol ctx callee)]
    (when (and (empty? (:directives callee)) (not (env/tag-node callee))
               (stable-transducer-root? ctx operator))
      (when-let [head (proofs/builtin-head ctx node)]
        (let [resolved-head (if (namespace head) head (symbol "clojure.core" (name head)))
              dependencies (case operator
                             clojure.core/replace '[clojure.core/map clojure.core/find clojure.core/val]
                             clojure.core/remove '[clojure.core/filter clojure.core/complement]
                             clojure.core/mapcat (into '[clojure.core/comp clojure.core/map] cat-transducer-dependencies)
                             clojure.core/partition-all '[clojure.core/vec clojure.core/unreduced]
                             clojure.core/partitionv-all '[clojure.core/partition-all clojure.core/vec clojure.core/unreduced]
                             clojure.core/partition-by '[clojure.core/vec clojure.core/unreduced
                                                         clojure.core/volatile! clojure.core/deref clojure.core/vreset!]
                             clojure.core/random-sample '[clojure.core/filter clojure.core/rand]
                             clojure.core/distinct '[clojure.core/volatile! clojure.core/deref clojure.core/contains? clojure.core/conj]
                             (clojure.core/dedupe clojure.core/interpose) '[clojure.core/volatile! clojure.core/deref clojure.core/vreset!]
                             clojure.core/take '[clojure.core/ensure-reduced clojure.core/volatile!]
                             (clojure.core/drop clojure.core/take-nth) '[clojure.core/volatile!]
                             clojure.core/take-while '[clojure.core/reduced]
                             clojure.core/drop-while '[clojure.core/volatile! clojure.core/deref clojure.core/vreset!]
                             (clojure.core/map-indexed clojure.core/keep-indexed) '[clojure.core/volatile!]
                             [])]
          (when (and (= resolved-head operator)
                     (every? #(stable-transducer-root? ctx %) dependencies))
            head))))))

(defn- known-transducer-form? [ctx node]
  (or (local-transducer ctx node)
      (let [args (args-of node)]
        (case (transducer-head ctx node)
          comp (and (seq args) (every? #(known-transducer-form? ctx %) args))
          (distinct dedupe) (empty? args)
          (map map-indexed filter remove take-while drop-while keep keep-indexed mapcat partition-by
               partition-all partitionv-all replace interpose random-sample take-nth take drop) (= 1 (count args))
          false))))

(defn- transducer-construction
  ([ctx node] (transducer-construction ctx node infer))
  ([ctx node infer-argument]
   (if (local-transducer ctx node)
     (infer ctx node)
     (let [head (transducer-head ctx node)
           args (args-of node)
           types (if (= 'comp head)
                   (mapv #(transducer-construction ctx % infer-argument) args)
                   (mapv #(infer-argument ctx %) args))]
       (when (#{'partition-all 'partitionv-all} head)
         (assignable! ctx (first args) (first types) (t/prim :number)))
       (record! ctx node (if (some #{t/never} types) t/never builtins/transducer-type))))))

(defn- infer-transducer-construction [ctx node]
  (if (known-transducer-form? ctx node)
    (transducer-construction ctx node infer-unused-callback)
    (infer ctx node)))

(defn- nonreturning-transducer-construction? [ctx node]
  (when (= t/never (probe ctx #(infer-transducer-construction % node)))
    (infer-transducer-construction ctx node)
    true))

(declare apply-transducer)

(defn- apply-transducer-stages
  ([ctx stages input] (apply-transducer-stages (map #(vector ctx %) stages) input))
  ([stages input]
   (reduce (fn [current [ctx stage]]
             ;; An opaque stage can change completion. Still check following forms.
             (let [output (apply-transducer ctx stage (or current {:element t/unknown}))]
               (when current output)))
           input stages)))

(defn- transducer-capture-context [ctx captured]
  (cond-> (assoc (:ctx captured) :transducer-alias-budget (:transducer-alias-budget ctx)
                                 :transducer-consumer (get ctx :transducer-consumer 'into)
                                 :transducer-unwrapped-initial? (:transducer-unwrapped-initial? ctx))
    (:quiet ctx) (assoc :quiet true)
    (:guards-disabled? ctx) (assoc :guards-disabled? true)
    (::opaque-root-redefs? ctx) (assoc ::opaque-root-redefs? true)))

(defn- probe-used-escape? []
  (some #(pos? (get @*trust* %)) [:cast :any :ignore]))

(defn- transducer-callback-items [ctx f indexed? items]
  (if indexed?
    (mapv (fn [index item] (apply-indexed-callback ctx f (t/lit (long index)) item))
          (range) items)
    (mapv #(apply-fn-node ctx f [%]) items)))

(defn- mapping-summary [ctx mapped precise?]
  (let [results (mapv #(eff ctx %) mapped)]
    {:result (apply t/union results)
     :positions (when (and precise? (not-any? #(or (= t/never %) (t/assumption %)) results))
                  results)}))

(defn- observe-ordered-cases [analysis]
  (if *case-observations*
    (observe-ordered-reduction analysis)
    (let [cases (volatile! {})
          result (binding [*case-observations* cases]
                   (observe-ordered-reduction analysis))]
      (report-case-observations! cases)
      result)))

(defn- observe-callback-positions [ctx items callback-results]
  (let [before-trust (some-> *trust* deref)
        before-diags (some-> *diags* deref count)
        mapped (observe-ordered-cases callback-results)]
    (mapping-summary ctx mapped (and (= before-diags (some-> *diags* deref count))
                                    (= before-trust (some-> *trust* deref))
                                    (not-any? t/assumption items)))))

(defn- check-mapped-items [ctx f indexed? items branches]
  (let [ctx (assoc ctx ::callback-bodies [f branches])]
    (observe-callback-positions ctx items #(transducer-callback-items ctx f indexed? items))))

(defn- mapping-argument-slot [arguments index item]
  (loop [slot 0]
    (if (= slot (count arguments))
      slot
      (let [[prior-index prior-item] (nth arguments slot)]
        (if (and (= index prior-index) (same-position-type? item prior-item))
          slot
          (recur (inc slot)))))))

(defn- layout-mapping-plan [layouts indexed?]
  (loop [remaining (seq layouts), arguments [], rows []]
    (if-let [layout (first remaining)]
      (when-let [[arguments row]
                 (reduce-kv (fn [[known row] i item]
                              (let [index (when indexed? i)
                                    slot (mapping-argument-slot known index item)]
                                (if (< slot transducer-position-limit)
                                  [(cond-> known (= slot (count known)) (conj [index item])) (conj row slot)]
                                  (reduced nil))))
                            [arguments []] layout)]
        (recur (next remaining) arguments (conj rows row)))
      {:arguments arguments :rows rows})))

(defn- keyword-mapping [ctx f indexed? items]
  (when (and (= :kw (:op f)) (empty? (:directives f)) (not (env/tag-node f)))
    (let [mapped (if indexed?
                   items
                   (let [lookups (mapv #(lookup-key ctx % (:val f)) items)]
                     (when (every? #(#{:req :opt :nil :absent} (:status %)) lookups)
                       (map (fn [{:keys [status type]}]
                              (case status
                                :req type
                                :opt (t/union type t/nil-t)
                                t/nil-t))
                            lookups))))]
      (when mapped
        (infer ctx f)
        (mapping-summary ctx mapped (not-any? t/assumption items))))))

(defn- check-mapped-layouts [ctx head f indexed? {:keys [layouts element]}]
  (if (and (not indexed?) (identity-transducer? ctx f)
           (proofs/stable-collection-callable? ctx 'clojure.core/identity))
    (do (infer ctx f) {:result element :layouts layouts})
    (let [keyword? (= :kw (:op f))
          construct (when-not indexed? (positional-constructor ctx f))
          stable-key-var? (and (= 'partition-by head) (empty? (:directives f)) (not (env/tag-node f))
                               (stable-transducer-root? ctx (proofs/guard-symbol ctx f)))
          branches (when-not (or keyword? construct) (ordered-inline-branches ctx f (if indexed? 2 1)))]
      (when (or branches keyword? construct stable-key-var?)
        (when-let [{:keys [arguments rows]} (layout-mapping-plan layouts (and indexed? (not keyword?)))]
          (let [{:keys [result positions] :as checked}
                (cond
                  keyword? (keyword-mapping ctx f indexed? (mapv second arguments))
                  construct (do (infer ctx f)
                                (mapping-summary ctx (mapv #(construct ctx [(second %)]) arguments) true))
                  :else
                  (let [ctx (cond-> ctx branches (assoc ::callback-bodies [f branches]))]
                    (observe-callback-positions
                     ctx (map second arguments)
                     #(mapv (fn [[index item]]
                              (if indexed?
                                (apply-indexed-callback ctx f (t/lit (long index)) item)
                                (apply-fn-node ctx f [item])))
                            arguments))))]
            (when checked
              {:result (t/with-assumption result (or (t/assumption result) (t/assumption element)))
               :layouts (when (and positions (not-any? #(#{:unknown :any} (:t %)) positions))
                          (mapv #(mapv positions %) rows))})))))))

(defn- positional-mapping [ctx f source indexed?]
  (when (and (#{:kw :fn-lit :list} (:op f)) (not *ordered-reduction*))
    (let [items (transducer-source-items ctx source)]
      (when (and (seq items) (<= (count items) transducer-position-limit)
                 (not-any? t/assumption items))
        (if (= :kw (:op f))
          (keyword-mapping ctx f indexed? items)
          (when-let [branches (ordered-inline-branches ctx f (if indexed? 2 1))]
            (check-mapped-items ctx f indexed? items branches)))))))

(defn- literal-key-type? [type]
  (or (exact-runtime-literal? type)
      (and (= :union (:t type)) (not (:platform type)) (not (t/assumption type))
           (every? exact-runtime-literal? (:types type)))))

(defn- mapped-transducer-items [ctx head f items]
  (let [indexed? (#{'map-indexed 'keep-indexed} head)
        keeping? (#{'keep 'keep-indexed} head)
        selecting? (or keeping? (#{'mapcat 'partition-by} head))
        callback-var (when selecting? (proofs/guard-symbol ctx f))]
    (when (and (or (nil? callback-var) (stable-transducer-root? ctx callback-var))
               (or (not (callback-node? ctx f))
                   (ordered-inline-reducer? ctx f (if indexed? 2 1))))
      (if (and (= 'partition-by head) (identity-transducer? ctx f)
               (proofs/stable-collection-callable? ctx 'clojure.core/identity)
               (every? literal-key-type? items))
        items
        (binding [*ordered-reduction* true]
          (probe ctx
                 (fn [analysis]
                   (let [mapped (transducer-callback-items analysis f indexed? items)]
                     (when-not (and selecting?
                                    (or (probe-used-escape?) (some t/assumption (concat items mapped))))
                       (if keeping?
                         (known-kept-items analysis mapped)
                         (when-not (some #(#{:never :unknown :any} (:t %)) mapped)
                           mapped)))))))))))

(defn- exact-runtime-literal? [{:keys [t val platform] :as type}]
  (and (#{:lit :nil} t) (not platform) (not (t/assumption type))
       (not (and (number? val) (Double/isNaN (double val))))))

(defn- literal-layout-alternatives [env items budget]
  (when (pos? budget)
    (let [items (vec items)]
      (reduce-kv (fn [layouts index item]
                   (if (exact-runtime-literal? item)
                     layouts
                     (let [limit (quot budget (count layouts))
                           choices (vec (take (inc limit) (t/members env item)))]
                       (if (and (seq choices) (<= (count choices) limit) (every? exact-runtime-literal? choices))
                         (into [] (mapcat (fn [layout] (mapv #(assoc layout index %) choices))) layouts)
                         (reduced nil)))))
                 [items] items))))

(defn- duplicate-removal-summary [env distinct? select items budget]
  (cond
    (every? exact-runtime-literal? items)
    (let [emitted (select items)
          size (count emitted)]
      {:lower size :upper size :items emitted})

    (not-any? t/assumption items)
    (if-let [alternatives (literal-layout-alternatives env items budget)]
      (let [emitted (mapv select alternatives)
            sizes (map count emitted)]
        {:lower (apply min sizes) :upper (apply max sizes) :layouts emitted})
      {:lower (if (and (seq items) (or distinct? (some #(excludes-dedupe-sentinel? env %) items))) 1 0)
       :upper (count items)})))

(defn- duplicate-removal-output [ctx distinct? {:keys [element items source-items layouts]}]
  (when (and (:transducer-unwrapped-initial? ctx) (not (t/assumption element)))
    (let [source (or items source-items)
          select (if distinct? distinct-positions dedupe-positions)]
      (if (and source (every? exact-runtime-literal? source))
        (positional-transducer-output (select source) nil)
        (when-let [layouts (or layouts (when source [source]))]
          (selected-transducer-layout-output layouts element
                                             (partial duplicate-removal-summary
                                                      (assoc (:env ctx) :strict-nil true) distinct? select)))))))

(defn- partition-by-transducer-items [items keys]
  (when (and keys (every? exact-runtime-literal? keys))
    (let [sentinel :clojure.core/none]
      (loop [entries (seq (map vector items keys)), prior sentinel, group [], groups []]
        (if-let [[item key] (first entries)]
          (let [value (:val key)]
            ;; partition-by uses the sentinel as the previous key, including after f returns it.
            (if (or (identical? prior sentinel) (= prior value))
              (recur (next entries) value (conj group item) groups)
              (recur (next entries) value [item] (conj groups (t/tuple group)))))
          (cond-> groups (seq group) (conj (t/tuple group))))))))

(defn- partition-by-group-bounds [keys]
  (if (seq keys)
    (reduce (fn [[lower upper] [prior key]]
              (let [known-prior? (exact-runtime-literal? prior)
                    known-pair? (and known-prior? (exact-runtime-literal? key))]
                (cond
                  (and known-prior? (identical? (:val prior) :clojure.core/none)) [lower upper]
                  (not known-pair?) [lower (inc upper)]
                  (= (:val prior) (:val key)) [lower upper]
                  :else [(inc lower) (inc upper)])))
            [1 1] (partition 2 1 keys))
    [0 0]))

(defn- partition-by-layout-summary [env identity-key? [items keys] budget]
  (if-let [groups (partition-by-transducer-items items keys)]
    (let [size (count groups)]
      {:lower size :upper size :items groups})
    (if-let [alternatives (literal-layout-alternatives env keys budget)]
      ;; An identity key fixes the value at that position as well as the group boundary.
      (let [layouts (mapv (fn [key-layout]
                            (partition-by-transducer-items (if identity-key? key-layout items) key-layout))
                          alternatives)
            sizes (map count layouts)]
        {:lower (apply min sizes) :upper (apply max sizes) :layouts layouts})
      (let [[lower upper] (partition-by-group-bounds keys)]
        {:lower lower :upper upper}))))

(defn- partition-by-layout-output [ctx f group layouts]
  (when (seq layouts)
    (selected-transducer-layout-output layouts group
                                       (partial partition-by-layout-summary (assoc (:env ctx) :strict-nil true)
                                                (identity-transducer? ctx f)))))

(defn- positional-predicate-decision [ctx f item]
  (let [[ret yes no] (apply-predicate ctx f item true)
        truthy? (predicate-truth-possible? ctx ret yes true)
        falsy? (predicate-truth-possible? ctx ret no false)]
    (when (and (not= truthy? falsy?) (not (#{:never :unknown :any} (:t ret)))
               (not-any? t/assumption [item ret yes no])
               (not (probe-used-escape?)))
      truthy?)))

(defn- predicate-transducer-plan [ctx head f items]
  (let [predicate (proofs/guard-symbol ctx f)]
    (when (and (or (nil? predicate) (stable-transducer-root? ctx predicate))
               (or (not (callback-node? ctx f)) (ordered-inline-reducer? ctx f 1)))
      ;; Probe only the positions at which the transducer calls its predicate.
      (binding [*ordered-reduction* true]
        (probe ctx
               (fn [analysis]
                 (loop [index 0, kept []]
                   (if-some [item (get items index)]
                     (when-some [truthy? (positional-predicate-decision analysis f item)]
                       (let [tested-count (inc index)]
                         (case head
                           take-while (if truthy?
                                        (recur tested-count (conj kept item))
                                        {:emitted kept :tested-count tested-count})
                           drop-while (if truthy?
                                        (recur tested-count kept)
                                        {:emitted (subvec items index) :tested-count tested-count})
                           (recur tested-count
                                  (if (= (= 'filter head) truthy?) (conj kept item) kept)))))
                     {:emitted kept :tested-count index}))))))))

(defn- apply-callback-transducer
  [ctx xf head f source-id input
   {:keys [element lower upper items source-items layouts] :or {lower 0} :as ordered-input}]
  (let [ctx (invoked-on-element ctx f source-id)
        indexed? (#{'map-indexed 'keep-indexed} head)
        keeping? (#{'keep 'keep-indexed} head)
        consumer (:transducer-consumer ctx)
        keep-positions? (and keeping?
                             (or (#{'into 'sequence 'eduction} consumer)
                                 (and (= 'transduce consumer) (:transducer-unwrapped-initial? ctx)
                                      (not (source-contains? (comp seq :directives) f)))))]
    (record! ctx xf (t/prim :fn))
    (if (= t/never element)
      (let [params (if indexed? [(t/prim :int) element] [element])]
        (if (callback-node? ctx f)
          (infer ctx f {:t :fn :arities [{:params params :ret t/unknown}]})
          (infer ctx f))
        (if (#{'map 'map-indexed 'filter 'remove 'take-while 'drop-while 'keep 'keep-indexed} head)
          ordered-input input))
      (let [{:keys [emitted tested-count]}
            (when (and items (#{'filter 'remove 'take-while 'drop-while} head))
              (predicate-transducer-plan ctx head f items))
            source (or items source-items)
            positional? (and (or indexed? keep-positions?) source (not *ordered-reduction*))
            inline-branches (when positional? (ordered-inline-branches ctx f (if indexed? 2 1)))
            mapping-items (when positional?
                            (or items (when (and (:transducer-unwrapped-initial? ctx)
                                                 (or inline-branches (= :kw (:op f))))
                                        source-items)))
            checked-mapping (when mapping-items
                              (if inline-branches
                                (check-mapped-items ctx f indexed? mapping-items inline-branches)
                                (keyword-mapping ctx f indexed? mapping-items)))
            mapped-layouts (when (and layouts (not *ordered-reduction*)
                                      (or (#{'map 'map-indexed} head)
                                          (and (:transducer-unwrapped-initial? ctx)
                                               (or (= 'mapcat head)
                                                   (and (= 'partition-by head) (not (t/assumption element)))))
                                          keep-positions?))
                             (check-mapped-layouts ctx head f indexed? ordered-input))
            kept (when-let [positions (and keeping? (:positions checked-mapping))]
                   (keep-position-summary ctx positions))
            mapped (case head
                     map (if-let [positions (or items
                                                (when (or (::map-source-entry-positions ctx)
                                                          (and source-items (positional-constructor ctx f)))
                                                  source-items))]
                           (mapped-transducer-items ctx head f positions)
                           (when (and source-items (not (t/assumption element)))
                             (mapped-ordered-positions ctx f source-items)))
                     (map-indexed keep keep-indexed)
                     (if checked-mapping
                       (if keeping?
                         (:items kept)
                         (let [positions (:positions checked-mapping)]
                           (when-not (some #(#{:unknown :any} (:t %)) positions) positions)))
                       (when-let [positions (if indexed? mapping-items items)]
                         (mapped-transducer-items ctx head f positions)))
                     (mapcat partition-by)
                     (when (and (:transducer-unwrapped-initial? ctx) source (not (t/assumption element)))
                       (mapped-transducer-items ctx head f source))
                     nil)
            tested-element (if (and tested-count (< tested-count (count items)))
                             (t/with-assumption (apply t/union (subvec items 0 tested-count))
                                                (t/assumption element))
                             element)
            [out predicate-minimum predicate-layout-output]
            (case head
              (map keep mapcat partition-by) [(or (:result mapped-layouts) (:result checked-mapping)
                                                 (apply-fn-node ctx f [element]))]
              (map-indexed keep-indexed)
              [(or (:result mapped-layouts) (:result checked-mapping) (apply-indexed-callback ctx f element))]
              (filter remove take-while drop-while)
              (predicate-transducer-result ctx head f tested-element ordered-input))
            constant-key? (and (= 'partition-by head) (:transducer-unwrapped-initial? ctx)
                               (not (t/assumption element)) (exact-runtime-literal? (eff ctx out)))
            output (case head
                     (keep keep-indexed) (t/remove-nil (:env ctx) (eff ctx out))
                     partition-by (length/with-bounds (coll-of :vector element)
                                                      (if constant-key? (max 1 lower) 1) upper)
                     out)
            minimum (case head
                      (map map-indexed) lower
                      partition-by (min 1 lower)
                      (keep keep-indexed)
                      (cond kept (:lower kept)
                            (keep-always-emits? ctx out) lower
                            (and indexed? (pos? lower) (keep-first-element? ctx f element)) 1
                            :else 0)
                      (or predicate-minimum 0))]
        (cond
          (= 'mapcat head) (flatten-transducer-output ctx f "mapcat cannot reduce callback result "
                                                      (assoc input :element out :items mapped :layouts (:layouts mapped-layouts)))
          (= 'partition-by head)
          (or (when-let [groups (partition-by-transducer-items source mapped)]
                (positional-transducer-output groups (t/assumption output)))
              (partition-by-layout-output ctx f output
                                          (cond
                                            (:layouts mapped-layouts) (map vector layouts (:layouts mapped-layouts))
                                            mapped [[source mapped]]))
              (transducer-output output minimum (if constant-key? 1 upper)))
          predicate-layout-output predicate-layout-output
          (:layouts mapped-layouts)
          (if keeping?
            (selected-transducer-layout-output (:layouts mapped-layouts) (t/with-assumption output (t/assumption out))
                                               (partial keep-position-summary ctx))
            (transducer-layout-output (:layouts mapped-layouts) (t/assumption output)))
          :else
          (if-some [positions (or emitted mapped)]
            (positional-transducer-output positions (t/assumption output))
            (cond-> (transducer-output output minimum (get kept :upper upper))
              (:layouts kept) (assoc :layouts (:layouts kept)))))))))

(defn- apply-transducer
  "Infer the emitted element type and its count bounds. Nil denotes an opaque stage."
  [ctx xf {:keys [element lower upper items source-items layouts] :or {lower 0} :as ordered-input}]
  (let [budget (or (:transducer-alias-budget ctx) (volatile! map-path-budget))
        ctx (assoc ctx :transducer-alias-budget budget)
        [f & more :as args] (args-of xf)
        head (transducer-head ctx xf)
        captured (local-transducer ctx xf)
        ;; Stages carry positional layouts only when they compute their ordered outputs.
        source-id (::source-id ordered-input)
        ordered-input (if (and source-id (not (or captured (= 'comp head) (identity-transducer? ctx xf))))
                        (dissoc ordered-input ::source-id)
                        ordered-input)
        input (dissoc ordered-input :items :source-items :layouts)]
    (cond
      captured
      (do (infer ctx xf)
          (if (neg? (vswap! budget dec))
            (do (unchecked-hof! ctx xf "transducer alias expansion budget exhausted" :analysis-budget) nil)
            (do (when-not (:quiet ctx) (vreset! (:used? captured) true))
                (apply-transducer (transducer-capture-context ctx captured) (:node captured) ordered-input))))

      (identity-transducer? ctx xf)
      (do (infer ctx xf) ordered-input)

      (cat-transducer? ctx xf)
      (do (record! ctx xf (t/prim :fn))
          (flatten-transducer-output ctx xf "cat cannot reduce input "
                                     (assoc ordered-input :items (or items source-items))))

      (and (= 'comp head) (or (seq args) (stable-transducer-root? ctx 'clojure.core/identity)))
      (let [out (apply-transducer-stages ctx args ordered-input)]
        (record! ctx xf (t/prim :fn))
        out)

      (and (= 'replace head) (= 1 (count args)))
      (let [table (infer ctx f)
            transform (replacement-mapper ctx f table upper)
            assumption (or (t/assumption table) (t/assumption element))]
        (record! ctx xf (if (= t/never table) t/never (t/prim :fn)))
        (cond
          layouts (transducer-layout-output (mapv #(mapv transform %) layouts) assumption)
          (or items source-items) (positional-transducer-output (mapv transform (or items source-items)) assumption)
          :else (transducer-output (transform element) lower upper)))

      (and (#{'distinct 'dedupe} head) (empty? args))
      (let [distinct? (= 'distinct head)]
        (record! ctx xf (t/prim :fn))
        (or (duplicate-removal-output ctx distinct? ordered-input)
            (assoc input :lower (if (or distinct? (excludes-dedupe-sentinel? (:env ctx) element))
                                  (min 1 lower) 0))))

      (and (= 'medley.core/distinct-by head) f (empty? more)
           (not (contains? (get-in ctx [:env :ns-defs 'medley.core]) 'distinct-by)))
      (do (record! ctx xf (t/prim :fn))
          (if (= t/never element) (infer ctx f) (apply-fn-node ctx f [element]))
          (assoc input :lower (min 1 lower)))

      (and (#{'partition-all 'partitionv-all} head) f (empty? more))
      (let [output (partition-all-transducer-output ctx head f ordered-input)]
        (record! ctx xf (t/prim :fn))
        output)

      (and (= 'interpose head) f (empty? more))
      (let [separator (eff ctx (infer ctx f))
            source (or items source-items)
            size (if source (count source) upper)
            output-size (interposed-length size)]
        (record! ctx xf (t/prim :fn))
        (if (and (:transducer-unwrapped-initial? ctx) (or source layouts) (not= t/never separator)
                 output-size (<= output-size transducer-position-limit))
          (let [insert-separator (interpose (dissoc separator :fresh))
                assumption (or (t/assumption separator) (t/assumption element))]
            (if layouts
              (transducer-layout-output (mapv #(into [] insert-separator %) layouts) assumption)
              (positional-transducer-output (into [] insert-separator source) assumption)))
          (transducer-output (interposed-element element separator upper)
                             (interposed-length lower)
                             (interposed-length upper))))

      (and (= 'random-sample head) f (empty? more))
      (let [p (eff ctx (infer ctx f))]
        (record! ctx xf (t/prim :fn))
        (when (and (not= t/never element)
                   (= :mismatch (:status (t/sub-result (:env ctx) p (t/prim :number)))))
          (assignable! ctx f p (t/prim :number)))
        (case (random-sample-mode ctx p)
          :none (transducer-output t/never 0)
          :all (if (t/assumption p) input ordered-input)
          (assoc input :lower 0)))

      (and (= 'take-nth head) f (empty? more))
      (let [amount (eff ctx (infer ctx f))
            positions (or items source-items)
            assumption (or (t/assumption element) (t/assumption amount))
            raw (:val (t/resolve-t (:env ctx) amount))
            step (when (and (integer? raw) (not (zero? raw))) (abs (bigint raw)))
            bounds (when (and (nil? raw) (not (:guards-disabled? ctx)))
                     (fixed-integer-bounds ctx amount true))
            zero-stride? (or (and (number? raw) (zero? raw)) (= [0 0] bounds))
            [minimum-step maximum-step] (when (and bounds (not zero-stride?))
                                          (let [[lo hi] bounds
                                                left (abs (bigint lo))
                                                right (abs (bigint hi))]
                                            [(if (<= lo 0 hi) 1 (min left right))
                                             (max left right)]))]
        (record! ctx xf (t/prim :fn))
        (when-not (= t/never element)
          (cond
            zero-stride?
            (report! ctx f "TSP2345" "take-nth transducer step cannot be zero")
            (= :mismatch (:status (t/sub-result (:env ctx) amount (t/prim :number))))
            (assignable! ctx f amount (t/prim :number))))
        (or (when (or positions layouts)
              (bounded-transducer-output positions layouts (or step minimum-step) (or step maximum-step)
                                         stride-transducer-items assumption))
            (transducer-output (t/with-assumption element (t/assumption amount))
                               (or (partition-count lower maximum-step) 0)
                               (or (partition-count upper (or step minimum-step)) upper))))

      (and (#{'take 'drop} head) f (empty? more))
      (let [amount (infer ctx f)
            positions (or items source-items)
            limit (ceiling-sequence-limit ctx (eff ctx amount))
            [minimum-limit maximum-limit]
            (if (some? limit)
              [limit limit]
              (when-not (:guards-disabled? ctx)
                (some->> (fixed-integer-bounds ctx amount true) (mapv #(max 0 %)))))
            take? (= 'take head)
            minimum (cond
                      (nil? maximum-limit) 0
                      take? (min lower minimum-limit)
                      :else (max 0 (-' lower maximum-limit)))
            maximum (cond
                      (nil? maximum-limit) upper
                      take? (if upper (min upper maximum-limit) maximum-limit)
                      upper (max 0 (-' upper minimum-limit)))]
        (record! ctx xf (t/prim :fn))
        (when-not (= t/never element)
          (assignable! ctx f amount (t/prim :number)))
        (or (when (or positions layouts)
              (bounded-transducer-output positions layouts minimum-limit maximum-limit
                                         (partial slice-transducer-items take?)
                                         (or (t/assumption element) (t/assumption amount))))
            (transducer-output (t/with-assumption element (t/assumption amount)) minimum maximum)))

      (and (#{'map 'map-indexed 'filter 'remove 'take-while 'drop-while
              'keep 'keep-indexed 'mapcat 'partition-by} head) f (empty? more))
      (apply-callback-transducer ctx xf head f source-id input ordered-input)

      :else
      (let [type (infer ctx xf)]
        (unchecked-hof! ctx xf (str (get ctx :transducer-consumer 'into)
                                   ": transducer input and output types not checked")
                        :unsupported-function (unknown-leaf-origin type))
        nil))))
