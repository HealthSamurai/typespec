(in-ns 'typespec.check)

(defn- truth-part [env ty truthy?]
  (let [members (t/members env ty)
        opaque? #(#{:unknown :any :var :rigid :ivar} (:t %))
        boolean? #(and (= :prim (:t %)) (= :boolean (:name %)))
        false-literal? #(and (= :lit (:t %)) (false? (:val %)))]
    (if (and truthy?
             (not-any? #(or (false-literal? %) (boolean? %) (opaque? %) (#{:some :brand} (:t %))) members))
      (t/remove-nil env ty)
      (apply t/union
             (for [m members
                   :let [falsy? (or (= :nil (:t m)) (false-literal? m))]
                   :when (and (or truthy? (not (::t/truthy? m)))
                              (if (= :brand (:t m))
                                (not= t/never (truth-part env (t/brand-base env m) truthy?))
                                (or (opaque? m) (boolean? m) (= :some (:t m))
                                    (= truthy? (not falsy?)))))]
               (cond
                 (boolean? m) (t/lit truthy?)
                 (and truthy? (= :unknown (:t m))) (assoc m :non-nil? true ::t/truthy? true)
                 (and truthy? (opaque? m)) (t/non-nil-leaf m)
                 (and (= :some (:t m)) (not truthy?)) (t/lit false)
                 :else m))))))

(defn- nil-part [env ty]
  (if (some t/may-be-nil-leaf? (t/members env ty)) t/nil-t t/never))

(defn- refine-alternatives [ctx path alternatives select]
  (refine-origin ctx path
                 (apply t/union (keep (fn [[leaf rebuild]]
                                        (when-let [narrowed (select leaf)]
                                          (rebuild narrowed)))
                                      alternatives))))

(defn- literal-type [v]
  (if (nil? v) t/nil-t (t/lit v)))

(defn- reader-parameter-token? [value]
  ;; The reader can replace these tokens inside an anonymous function.
  (boolean (re-matches #"%(?:&|[0-9]+)?" (name value))))

(defn- equality-literal-type [node]
  (if (literal-node? node)
    (literal-type (:val node))
    (let [value (stable-map-key node)]
      (when (and (symbol? value) (not (reader-parameter-token? value)))
        (t/lit value)))))

(defn- finite-value? [ty]
  (#{:lit :nil} (:t ty)))

(defn- boolean-type? [ty]
  (= (t/prim :boolean) (t/strip ty)))

(defn- expand-boolean [ty]
  (if (boolean-type? ty) [(t/lit false) (t/lit true)] [ty]))

(defn- found-value-path [ctx node]
  (when (and (= 'val (proofs/builtin-head ctx node)) (= 2 (count (:children node))))
    (let [entry (second (:children node))
          local (when-not (env/tag-node entry) (plain-local ctx entry))
          {:keys [head test]} (active-condition ctx local)]
      (when (= 'find head)
        (let [[_ source key-node] (:children test)]
          (when-let [[key] (stable-lookup-key ctx key-node)]
            (when-let [{:keys [type path] :as subject} (stable-path ctx source)]
              (let [field (conj path (cond
                                       (nil? key) t/nil-t
                                       (integer? key) {:map-key key}
                                       :else key))]
                (when (required-map-projection? ctx type field)
                  (assoc subject :path field))))))))))

(defn- refine-path [ctx node split]
  (let [subject (stable-path ctx node)
        projected-local (when (some optional-position-index (:path subject)) (plain-local ctx node))
        alternatives (when subject (path-alternatives ctx (:type subject) (:path subject) true node))
        local (when-not alternatives (plain-local ctx node))
        subject (if local {:local local :path [] :type (get-in ctx [:locals local])} subject)
        alternatives (or alternatives (when local (path-alternatives ctx (get-in ctx [:locals local]) [])))]
    (when alternatives
      (let [split-leaves (fn [leaves] (map (fn [[leaf rebuild]] [(split leaf) rebuild]) leaves))
            parts (split-leaves alternatives)
            field (found-value-path ctx node)
            field-parts (when field
                          (when-let [leaves (path-alternatives ctx (:type field) (:path field) true)]
                            (split-leaves leaves)))
            branch (fn [i]
                     (when-let [branch (refine-alternatives ctx subject parts #(nth % i))]
                       (let [polarity (if (zero? i) :truthy :falsey)
                             branch (remember-refinement ctx branch subject polarity)]
                         (if field-parts
                           (when-let [refined (refine-alternatives branch field field-parts #(nth % i))]
                             (remember-refinement branch refined field polarity))
                           (cond-> branch
                             projected-local
                             (assoc-in [:locals projected-local]
                                       (apply t/union (keep #(nth (first %) i) parts))))))))]
        [(branch 0) (branch 1)]))))

(defn- guard-call-contexts [ctx args summary]
  (let [env (:env ctx)
        refine (fn [branch arg projection]
                 (refine-path branch arg #(mapv (fn [ty] (when-not (= t/never ty) ty))
                                                (guards/apply-summary env projection %))))]
    (if-let [projections (:projections summary)]
      (reduce-kv (fn [branches index projection]
                   (mapv (fn [branch sign]
                           (when branch
                             (if-let [refined (refine branch (nth args index) projection)]
                               (nth refined sign)
                               branch)))
                         branches [0 1]))
                 [ctx ctx] projections)
      (refine ctx (first args) summary))))

(defn- equality-parts [ctx value leaf]
  (let [literal (literal-type value)
        integer-match (t/fixed-integer-match value leaf)]
    (cond
      (finite-value? leaf) (if (= value (:val leaf)) [leaf nil] [nil leaf])
      (= :never (:t leaf)) [nil nil]
      (boolean-type? leaf)
      (if (boolean? value) [literal (t/lit (not value))] [nil leaf])
      integer-match [(when-not (= t/never integer-match) integer-match) leaf]
      (and (= :prim (:t leaf)) (not (t/sub? (:env ctx) literal leaf))) [nil leaf]
      :else [literal leaf])))

(defn- keyword-dispatch-subject [ctx test]
  ;; keyword is the identity on keywords and nil. Keep the original map
  ;; variant only when no conversion (e.g. string -> keyword) is possible.
  (when (and (= :list (:op test)) (= 2 (count (:children test)))
             (empty? (:directives test)) (not (env/tag-node test))
             (not (:guards-disabled? ctx))
             (empty? (:directives (first (:children test))))
             (not (env/tag-node (first (:children test))))
             (= 'clojure.core/keyword (proofs/guard-symbol ctx (first (:children test))))
             (proofs/stable-collection-callable? ctx 'clojure.core/keyword))
    (when-let [{:keys [type path] :as subject} (stable-path ctx (second (:children test)))]
      (let [paths (path-alternatives ctx type path true)]
        (when (and (seq paths)
                   (every? (fn [[leaf]] (or (= :nil (:t leaf))
                                            (and (= :lit (:t leaf)) (keyword? (:val leaf)))))
                           paths))
          (assoc subject :alternatives paths))))))

(defn- equality-contexts [ctx expr value]
  (if-let [{:keys [alternatives] :as subject} (keyword-dispatch-subject ctx expr)]
    (mapv (fn [matches?]
            (refine-alternatives ctx subject alternatives
                                 #(when (= matches? (= value (:val %))) %)))
          [true false])
    (refine-path ctx expr #(equality-parts ctx value %))))

(declare ^:private root-initialized?)

(defn- stable-keyword-root [ctx node]
  (when (and (= :sym (:op node)) (empty? (:directives node)) (not (env/tag-node node))
             (not (contains? (:possible-bindings ctx) (:val node))))
    (when-let [sym (proofs/guard-symbol ctx node)]
      (let [initializer (env/stable-var-initializer (:env ctx) sym)
            type (or (:literal-root initializer) (get-in initializer [:constant :type]))]
        (when (and (= :lit (:t type)) (keyword? (:val type))
                   (root-initialized? ctx sym [initializer] node))
          (:val type))))))

(defn- named-keyword-contexts [ctx subject marker]
  (when (plain-local ctx subject)
    (when-let [keyword (stable-keyword-root ctx marker)]
      (equality-contexts ctx subject keyword))))

(defn- keyword-tag-lookup [node value]
  (let [[key receiver & extra] (:children node)]
    (when (and (keyword? value) (= :list (:op node)) (= :kw (:op key)) receiver (empty? extra)
               (literal-node? key) (empty? (:directives node)) (not (env/tag-node node)))
      [key receiver])))

(defn- matching-tag-contexts [ctx selector lookup]
  (when (and (= :list (:op lookup)) (empty? (:directives lookup)) (not (env/tag-node lookup)))
    (let [[tag row & more] (:children lookup)]
      (when (and (empty? more) (= :kw (:op tag)) (literal-node? tag))
        (when-let [pair (local-index-pair ctx row selector)]
          [(assoc-in ctx [::matching-tags pair] (:val tag)) ctx])))))

(defn- keyword-tag-contexts [ctx expr value]
  (when (and (not (:guards-disabled? ctx)) (keyword? value))
    (let [[_ source selector & extra] (:children expr)
          [key receiver] (or (keyword-tag-lookup expr value)
                             (when (and (= 'get (proofs/builtin-head ctx expr)) (empty? extra)
                                        (= :kw (:op selector)) (literal-node? selector)
                                        (empty? (:directives expr)) (not (env/tag-node expr))
                                        (not (get-in ctx [:env :var-declarations 'clojure.core/get :root-may-change?])))
                               [selector source]))]
      (when key
        (let [plan [:key-equal {:key (:val key) :value value}]]
          (refine-path ctx receiver #(mapv (fn [part] (when-not (= t/never part) part))
                                          (guards/split (:env ctx) plan %))))))))

(defn- count-source [ctx expr]
  (let [[source & extra] (rest (:children expr))]
    (when (and source (empty? extra) (not (:guards-disabled? ctx))
               (= 'count (proofs/builtin-head ctx expr))
               (proofs/stable-collection-callable? ctx 'clojure.core/count))
      source)))

(defn- vector-peek-source [ctx node]
  (let [[_ source & extra] (:children node)]
    (when (and (= :list (:op node)) source (empty? extra) (= 'peek (proofs/builtin-head ctx node))
               (not (env/tag-node source)) (not (:guards-disabled? ctx))
               (proofs/stable-collection-callable? ctx 'clojure.core/peek))
      (when-let [local (plain-local ctx source)]
        (when (every? #(or (vector-member? %) (#{:nil :never} (:t %)))
                      (t/members (:env ctx) (get-in ctx [:locals local])))
          source)))))

(defn- count-measurement [ctx expr]
  (or (when-let [source (count-source ctx expr)] {:source source})
      (when-let [local (when-not (env/tag-node expr) (plain-local ctx expr))]
        (let [{:keys [head test]} (active-condition ctx local)]
          (when (= 'count head)
            (when-let [source (count-source ctx test)]
              {:source source :snapshot? true}))))))

(defn- stable-count-shape? [member]
  (let [shape (t/count-shape member)]
    (and (not (or (:platform member) (:java-map-classes member) (:java-map-content member)))
         (or (#{:nil :map :map-of} (:t shape))
             (and (= :coll (:t shape)) (#{:vector :set} (:kind shape)))
             (= :string (:name shape))
             (array-component member)))))

(defn- measured-count-parts [snapshot? split zero-branch member]
  ;; A saved size can become stale. A nonzero measurement still establishes
  ;; that the source value was present.
  (cond-> (if (and snapshot? (not (stable-count-shape? member)))
            [member member]
            (split member))
    (some? zero-branch)
    (update (- 1 zero-branch) (fn [part]
                               (let [present (t/non-nil-leaf part)]
                                 (when-not (= t/never present) present))))))

(defn- string-search-operand [ctx node]
  (cond
    (and (= :str (:op node)) (literal-node? node)) [:literal (:val node)]
    (not (env/tag-node node))
    (when-let [local (plain-local ctx node)]
      (let [type (get-in ctx [:locals local])]
        (when (and (not (t/assumption type))
                   (guards/proves? (:env ctx) type (t/prim :string)))
          (when-let [id (get-in ctx [:binding-ids local])] [:local id]))))))

(defn- character-match [ctx node operators]
  ;; A nonempty match of a singleton character set proves one UTF-16
  ;; code unit occurs in this immutable string, at an unknown position.
  (when (and (= :list (:op node)) (= 3 (count (:children node)))
             (not (:guards-disabled? ctx)))
    (let [[_ pred text] (:children node)
          [ch] (:children pred)]
      (when (and (= :set (:op pred)) (= 1 (count (:children pred)))
                 (= :char (:op ch)) (char? (:val ch))
                 (every? #(and (empty? (:directives %)) (not (env/tag-node %))) [pred ch]))
        (when-let [op (operators (proofs/stable-proof-head ctx node))]
          (when (proofs/stable-collection-callable? ctx op)
            (when-let [haystack (string-search-operand ctx text)]
              [haystack [:literal (str (:val ch))]])))))))

(defn- record-character-match [branches ctx pair hit]
  (update (or branches [ctx ctx]) hit
          #(when % (update % ::substring-facts (fnil conj #{}) [pair :present]))))

(defn- require-nonempty-binding [ctx [local id mapped-output?]]
  (if (and ctx (identical? id (get-in ctx [:binding-ids local])))
    (if-let [parts (refine-path ctx {:op :sym :val local}
                                ;; A unary map over a persistent vector has a stable length,
                                ;; even though arbitrary lazy sequences need not.
                                (partial measured-count-parts (not mapped-output?) (partial guards/count-parts 0) 0))]
      (second parts)
      ctx)
    ctx))

(defn- require-nonempty-inputs [ctx source-id]
  ;; Walk back through earlier bindings only. Unlike filterv, a unary map or mapv
  ;; also preserves non-emptiness in the forward direction.
  (loop [c ctx, id source-id]
    (let [c (reduce require-nonempty-binding c (get (::mapped-outputs c) id))
          [local parent :as input] (get (::nonempty-inputs c) id)]
      (if (and c input (identical? parent (get-in c [:binding-ids local])))
        (recur (require-nonempty-binding c input) parent)
        c))))

(defn- size-contexts [ctx source split zero-branch]
  (let [branches (refine-path ctx source split)
        branches (if-let [pair (when (some? zero-branch)
                                 (character-match ctx source '#{clojure.core/filter clojure.core/filterv}))]
                   (record-character-match branches ctx pair (- 1 zero-branch))
                   branches)]
    (if-let [id (when (and branches (some? zero-branch) (::nonempty-inputs ctx)
                           (not (:guards-disabled? ctx)))
                  (get (:binding-ids ctx) (plain-local ctx source)))]
      (update branches (- 1 zero-branch) require-nonempty-inputs id)
      branches)))

(defn- stable-counted-vector [ctx source]
  (when-let [local (when-not (env/tag-node source) (plain-local ctx source))]
    (let [type (local-type ctx local)
          members (t/members (:env ctx) type)]
      (when (and (not (t/assumption type)) (some vector-member? members)
                 (every? #(or (= :nil (:t %)) (and (vector-member? %) (stable-count-shape? %))) members))
        (get-in ctx [:binding-ids local])))))

(defn- counted-vector-source [ctx expr]
  (when-let [source (:source (count-measurement ctx expr))]
    (when (stable-counted-vector ctx source) source)))

(defn- counted-vector-body [ctx source]
  (or (second (refine-path ctx source (partial guards/count-order-parts 1))) ctx))

(defn- count-equality-contexts [ctx expr size]
  (when-let [{:keys [source snapshot?]} (and (integer? size) (count-measurement ctx expr))]
    (let [zero-branch (if (zero? size) 0 1)]
      (size-contexts ctx source (partial measured-count-parts snapshot? (partial guards/count-parts size)
                                         zero-branch) zero-branch))))

(defn- chained-count-contexts [ctx args]
  ;; On success every measured size equals the literal. A mismatch does
  ;; not identify which collection differs, so retain the original context.
  (when-let [size (some #(when (and (= :num (:op %)) (literal-node? %) (int? (:val %)))
                          (:val %)) args)]
    [(reduce (fn [branch arg]
               (if-let [parts (count-equality-contexts branch arg size)]
                 (or (first parts) (reduced nil))
                 branch))
             ctx args)
     ctx]))

(defn- applied-predicate [ctx node]
  (when (and (not (:guards-disabled? ctx)) (= :list (:op node)) (= 3 (count (:children node))))
    (let [[head predicate source] (:children node)
          op (proofs/guard-symbol ctx predicate)]
      (when (and (= 'clojure.core/apply (proofs/guard-symbol ctx head))
                 (#{'clojure.core/= 'clojure.core/not= 'clojure.core/distinct?} op)
                 (every? #(and (empty? (:directives %)) (not (env/tag-node %))) [node head predicate source])
                 (proofs/stable-collection-callable? ctx 'clojure.core/apply)
                 (proofs/stable-collection-callable? ctx op)
                 (or (not= op 'clojure.core/not=)
                     (every? #(proofs/stable-collection-callable? ctx %) '[clojure.core/= clojure.core/not])))
        (when-let [local (plain-local ctx source)]
          (when (every? #(or (#{:nil :never} (:t %)) (vector-member? %))
                        (t/members (:env ctx) (get-in ctx [:locals local])))
            [op source]))))))

(defn- applied-predicate-contexts [ctx [op source]]
  ;; All three reject zero arguments. Only not= is false on a singleton.
  (let [parts (or (refine-path ctx source (fn [member]
                                           [(second (guards/count-order-parts 1 member))
                                            (second (guards/count-order-parts 2 member))]))
                  [ctx ctx])]
    (if (= op 'clojure.core/not=) (vec (rseq parts)) parts)))

(def ^:private reversed-order '{< > > < <= >= >= <=})

(defn- count-index-pair [ctx source index]
  (or (local-index-pair ctx source index)
      (when (and (= :list (:op index)) (= 2 (count (:children index)))
                 (empty? (:directives index)) (not (env/tag-node index)))
        (let [[head operand] (:children index)
              operator (proofs/guard-symbol ctx head)]
          (when (and (#{'clojure.core/inc 'clojure.core/dec} operator)
                     (empty? (:directives head)) (not (env/tag-node head))
                     (proofs/stable-collection-callable? ctx operator))
            (when-let [[source-id index-id] (local-index-pair ctx source operand)]
              [source-id [operator index-id]]))))))

(defn- count-order-contexts [ctx op a b]
  (let [left (count-measurement ctx a)
        [op measurement bound] (if left
                                 [op left b]
                                 [(reversed-order op) (count-measurement ctx b) a])]
    (when-let [{:keys [source snapshot?]} measurement]
      (let [bounds (cond
                     (and (literal-node? bound) (integer? (:val bound)))
                     [(:val bound) (:val bound)]

                     (not (env/tag-node bound))
                     (when-let [local (plain-local ctx bound)]
                       (fixed-integer-bounds ctx (get-in ctx [:locals local]))))
            branches (when-let [[lo hi] bounds]
                       (let [offset (if (#{'<= '>} op) 1 0)
                             lower (+' lo offset)
                             upper (+' hi offset)
                             split (if (= lower upper)
                                     (partial guards/count-order-parts lower)
                                     (fn [member]
                                       [(first (guards/count-order-parts upper member))
                                        (second (guards/count-order-parts lower member))]))
                             zero-branch (cond (pos? lower) 0 (not (pos? upper)) 1)
                             branches (size-contexts ctx source (partial measured-count-parts snapshot? split zero-branch) zero-branch)]
                         (if (#{'< '<=} op) branches (some-> branches rseq vec))))
            guard-branch ({'> 0 '<= 1} op)
            pair (when guard-branch (count-index-pair ctx source bound))]
        ;; A saved count still describes a stable collection at the same binding.
        (if (and pair
                 (or (not snapshot?)
                     (every? stable-count-shape? (t/members (:env ctx) (get-in ctx [:locals (:val source)])))))
          (update (or branches [ctx ctx]) guard-branch
                  (fn [branch] (when branch (update branch ::index-below-count (fnil conj #{}) pair))))
          branches)))))

(defn- repeated-vector-index-facts [ctx counts size index include-size?]
  (when-not (or (env/tag-node size) (env/tag-node index))
    (let [bindings (:binding-ids ctx)
          size-id (get bindings (plain-local ctx size))
          index-id (get bindings (plain-local ctx index))
          padded (get counts [size-id 1])
          receivers (if include-size? padded (concat padded (get counts [size-id 0])))]
      (when index-id
        (map #(vector % index-id) receivers)))))

(defn- repeated-vector-count-contexts [ctx counts op a b contexts]
  (let [[size index strict-branch] (case op > [a b 0] <= [a b 1] < [b a 0] >= [b a 1])
        strict (seq (repeated-vector-index-facts ctx counts size index false))
        inclusive (seq (repeated-vector-index-facts ctx counts index size true))
        add-facts (fn [branch facts]
                    (when branch (update branch ::index-below-count (fnil into #{}) facts)))]
    (when (or strict inclusive)
      (cond-> (or contexts [ctx ctx])
        strict (update strict-branch add-facts strict)
        inclusive (update (- 1 strict-branch) add-facts inclusive)))))

(defn- padded-size-order-contexts [ctx op a b contexts]
  (let [[size index strict-branch] (case op > [a b 0] <= [a b 1] < [b a 0] >= [b a 1])
        sizes (::rectangular-sizes ctx)
        add-bound (fn [branch size index strict?]
                    (if-let [[size-id index-id :as pair] (and branch (local-index-pair ctx size index))]
                      (if (contains? sizes size-id)
                        (cond-> (update branch ::padded-index-bounds (fnil conj #{}) pair)
                          strict? (update ::padded-index-bounds conj [size-id ['clojure.core/inc index-id]]))
                        branch)
                      branch))]
    (-> contexts
        (update strict-branch add-bound size index true)
        (update (- 1 strict-branch) add-bound index size false))))

(defn- split-below-fixed [cutoff]
  (let [below (t/fixed-int-range Long/MIN_VALUE cutoff)]
    (if (= t/never below)
      (fn [leaf] [nil leaf])
      #(mapv (fn [part] (when-not (= t/never part) part))
             (guards/fixed-integer-range-parts % below)))))

(defn- fixed-order-parts [ctx op source [lo hi]]
  ;; For x < y, the true branch can use max(y), while the false branch can use min(y).
  (let [offset (if (#{'<= '>} op) 1 0)
        lower (+' lo offset)
        upper (+' hi offset)
        split-upper (split-below-fixed upper)
        split (if (= lower upper)
                split-upper
                (let [split-lower (split-below-fixed lower)]
                  (fn [leaf] [(first (split-upper leaf)) (second (split-lower leaf))])))
        parts (refine-path ctx source split)]
    (if (#{'< '<=} op) parts (some-> parts rseq vec))))

(defn- sentinel-equality-contexts [ctx a b branches]
  (let [limits (::loop-index-limits ctx)
        strict (fn [index size]
                 (when-let [[size-id index-id] (local-index-pair ctx size index)]
                   (let [[limit upper] (get limits index-id)]
                     (when (= limit size-id)
                       [index index-id size-id upper]))))]
    (if-let [[index index-id size-id upper] (or (strict a b) (strict b a))]
      (update branches 1
              (fn [branch]
                (when-let [below (and branch (get (fixed-order-parts branch '< index [upper upper]) 0 branch))]
                  (update below ::padded-index-bounds conj [size-id ['clojure.core/inc index-id]]))))
      branches)))

(defn- fixed-order-local-type [ctx node]
  (when-let [local (when-not (env/tag-node node) (plain-local ctx node))]
    (let [type (local-type ctx local)]
      (when (every? #(or (:fixed-int? %) (:int-range %) (fixed-literal? %) (guards/boxed-integer? %))
                    (t/members (:env ctx) type))
        type))))

(defn- fixed-order-boundary [ctx type]
  (when-not (or (t/assumption type) (some t/assumption (t/members (:env ctx) type)))
    (fixed-integer-bounds ctx type)))

(defn- fixed-order-contexts [ctx op a b]
  (when-not (or (:guards-disabled? ctx) (::opaque-root-redefs? ctx))
    (if (or (literal-node? a) (literal-node? b))
      (let [[op source boundary] (if (literal-node? b) [op a b] [(reversed-order op) b a])
            value (:val boundary)]
        (when (and (int? value) (fixed-order-local-type ctx source))
          (fixed-order-parts ctx op source [value value])))
      (when-let [a-type (fixed-order-local-type ctx a)]
        (when-let [b-type (fixed-order-local-type ctx b)]
          (let [a-bounds (fixed-order-boundary ctx a-type)
                b-bounds (fixed-order-boundary ctx b-type)]
            (when (or a-bounds b-bounds)
              (let [op-b (reversed-order op)
                    [yes no] (or (when b-bounds (fixed-order-parts ctx op a b-bounds)) [ctx ctx])]
                (if a-bounds
                  [(when yes (get (fixed-order-parts yes op-b b a-bounds) 0 yes))
                   (when no (get (fixed-order-parts no op-b b a-bounds) 1 no))]
                  [yes no])))))))))

(defn- invalid-parts [ctx leaf]
  (cond
    (= t/never leaf) [nil nil]
    (or (#{:coll :map :map-of :fn} (:t leaf))
        (= :mismatch (:status (t/sub-result (:env ctx) (t/lit conform/invalid-key)
                                            (or (:upper-bound leaf) leaf)))))
    [nil leaf]
    :else (equality-parts ctx conform/invalid-key leaf)))

(defn- presence-parts [env key leaf]
  (case (:t leaf)
    :nil [nil leaf]
    :never [nil nil]
    (:map :map-of)
    (let [shape (if (= :map-of (:t leaf)) (indexed-map-shape leaf) leaf)]
      (if (contains? (:req shape) key)
        [shape nil]
        (if-let [field (optional-map-value env shape key)]
          (if (= t/never field)
            [nil leaf]
            [(t/assoc-map-field shape key field) (assoc-in shape [:opt key] t/never)])
          [leaf leaf])))
    [leaf leaf]))

(def ^:private scalar-primitives #{:int :double :number :string :keyword :boolean :symbol})

(defn- predicate-parts [ctx head target leaf]
  (let [tag (:t leaf)
        env (:env ctx)
        pred (second (primitive-predicates head))
        range (t/fixed-integer-predicate-range head)]
    (cond
      (= :brand tag)
      (mapv #(when % (assoc leaf :base %)) (predicate-parts ctx head target (t/brand-base env leaf)))
      (= 'int? head) (mapv #(when-not (= t/never %) %) (guards/fixed-integer-parts leaf))
      range (mapv #(when-not (= t/never %) %) (guards/fixed-integer-range-parts leaf range))
      (= :never tag) [nil nil]
      (#{:unknown :any} tag) [target leaf]
      (and (finite-value? leaf) pred)
      (if (pred (:val leaf)) [leaf nil] [nil leaf])
      (= :nil tag) [nil leaf]
      (t/sub? env leaf target) [leaf nil]
      (t/sub? env target leaf) [target leaf]
      (and (= :prim tag) (= :prim (:t target))
           (or (scalar-primitives (:name leaf)) (scalar-primitives (:name target))))
      [nil leaf]
      :else [target leaf])))

(defn- final-value-class [leaf]
  (let [^Class candidate (case (:t leaf)
                           :class (t/load-class (:name leaf))
                           :prim (or (some-> (:java-boxed-class leaf) t/load-class)
                                     (when-not (#{:int :double :number} (:name leaf))
                                       (some-> (t/prim->class (:name leaf)) t/load-class)))
                           :lit (let [value (:val leaf)]
                                  (if (number? value) (t/literal-number-class leaf) (class value)))
                           nil)]
    (when (and candidate (not (.isArray candidate)) (not (.isPrimitive candidate))
               (Modifier/isFinal (.getModifiers candidate)))
      candidate)))

(defn- instance-parts [ctx class-name leaf]
  (cond
    (= "java.lang.Object" class-name)
    [(when-not (#{:nil :never} (:t leaf)) leaf)
     (when (#{:nil :unknown :any} (:t leaf)) t/nil-t)]

    (guards/incompatible-class-test? class-name leaf) [nil leaf]

    (and (:plain-map? leaf) (contains? (get-in ctx [:env :record-classes]) class-name))
    [nil leaf]

    (and (= "clojure.lang.IRecord" class-name)
         (= :map (:t leaf)) (not (:record leaf))
         (or (:plain-map? leaf) (:fresh leaf)))
    [nil leaf]

    (and (= "clojure.lang.Sequential" class-name)
         (= :prim (:t leaf)) (#{:keyword :symbol} (:name leaf)))
    [nil leaf]

    (and (= "clojure.lang.Sequential" class-name) (#{:unknown :any} (:t leaf)))
    (let [[yes no] (guards/sequential-marker-parts leaf)]
      [yes (when-not (= t/never no) no)])

    (when-let [^Class actual (final-value-class leaf)]
      (when-let [^Class expected (t/load-class class-name)]
        (not (.isAssignableFrom expected actual))))
    [nil leaf]

    :else
    (let [target (t/class-type class-name)
          [positive negative] (predicate-parts ctx 'instance? target leaf)]
      (if (#{:int :double} (:name target))
        [positive (when-not (= :never (:t leaf)) leaf)]
        [positive negative]))))

(defn- class-equality-contexts [ctx call class-node]
  (let [[subject & more] (rest (:children call))]
    (when (and (not (:guards-disabled? ctx)) (= 'class (proofs/builtin-head ctx call)) subject (empty? more))
      (when-let [^Class clazz (some-> (class-symbol-name ctx class-node) t/load-class)]
        (let [class-name (.getName clazz)
              array? (.isArray clazz)
              modifiers (.getModifiers clazz)
              final? (and (not array?) (Modifier/isFinal modifiers))]
          (if (and (not array?) (Modifier/isAbstract modifiers))
            [nil ctx]
            (refine-path ctx subject
                         (fn [leaf]
                           (let [[matching other] (instance-parts ctx class-name leaf)]
                             [matching (if final? other (when-not (= t/never leaf) leaf))])))))))))

(def ^:private jvm-array-classes
  ["[Ljava.lang.Object;" "[Z" "[B" "[C" "[S" "[I" "[J" "[F" "[D"])

(defn- array-class-branch-type [leaf]
  (cond
    (array-component leaf) (dissoc leaf :platform)

    (:upper-bound leaf) (array-class-branch-type (:upper-bound leaf))

    (= :union (:t leaf)) (apply t/union (map array-class-branch-type (:types leaf)))

    (#{:unknown :any :some} (:t leaf))
    (apply t/union (map t/class-type jvm-array-classes))

    (= :class (:t leaf))
    (if-let [^Class declared (t/load-class (:name leaf))]
      (apply t/union
             (for [name jvm-array-classes
                   :when (.isAssignableFrom declared (t/load-class name))]
               (t/class-type name)))
      leaf)

    (#{:nil :lit :prim :coll :map :map-of} (:t leaf)) t/never
    :else leaf))

(declare ^:private java-static? ^:private dot-static-class)

(defn- array-class-test-receiver [ctx head args]
  (let [[receiver member step & extra] args]
    (case head
      .isArray (when (nil? member) receiver)
      . (when (and member (nil? step)
                   (or (= 'isArray (:val member))
                       (and (= :list (:op member)) (= 1 (count (:children member)))
                            (= 'isArray (:val (first (:children member))))))
                   (not (dot-static-class ctx receiver)))
          receiver)
      some-> (when (and step (empty? extra) (= '.isArray (:val step)))
               {:op :list :children [member receiver]})
      (when (and (nil? member) (= "java.lang.Class" (java-static? ctx head))) receiver))))

(defn- class-object-array-parts [leaf]
  (if (and (= :class (:t leaf)) (= "java.lang.Class" (:name leaf)))
    (let [present (dissoc leaf :platform)
          array? (:java-class-array? present)]
      [(when-not (false? array?) (assoc present :java-class-array? true))
       (when-not (true? array?) (assoc present :java-class-array? false))])
    (if (= :nil (:t leaf)) [nil nil] [leaf leaf])))

(defn- array-class-contexts [ctx test head]
  (when (and (#{'.isArray '. 'some-> 'Class/.isArray 'java.lang.Class/.isArray} head)
             (not (:guards-disabled? ctx)))
    (when-let [receiver (array-class-test-receiver ctx head (rest (:children test)))]
      (let [[source & more] (rest (:children receiver))]
        (cond
          (and source (empty? more) (= 'class (proofs/builtin-head ctx receiver)))
          (refine-path ctx source (fn [leaf]
                                    (let [array (array-class-branch-type leaf)]
                                      [(when-not (= t/never array) array) leaf])))

          (not= 'some-> head) (refine-path ctx receiver class-object-array-parts))))))
