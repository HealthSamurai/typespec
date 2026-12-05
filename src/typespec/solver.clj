(ns typespec.solver
  "Pure, bounded rank-1 constraint solving. Fresh identity is local to each opening."
  (:require [typespec.length :as length]
            [typespec.types :as t]))

(defn substitute
  "Capture-free substitution by variable identity, visiting type positions only."
  [ty substitution]
  (let [s #(substitute % substitution)]
    (case (:t ty)
      (:var :ivar :rigid) (get substitution (:id ty) ty)
      :all (let [sub (apply dissoc substitution (map :id (:binders ty)))]
             (update ty :body #(substitute % sub)))
      :fn (update ty :arities #(mapv (fn [a] (cond-> (-> a (update :params (fn [ps] (mapv s ps))) (update :ret s))
                                               (:rest a) (update :rest s)
                                               (:kwargs a) (update :kwargs s))) %))
      :coll (cond-> (update ty :of s)
              (:items ty) (update :items #(mapv s %))
              (:prefix-items ty) (update :prefix-items #(mapv s %))
              (:seqable-element ty) (update :seqable-element s)
              (:entry-map ty) (update :entry-map s))
      (:atom :volatile) (update ty :of s)
      :brand (update ty :base s)
      :map-of (-> ty (update :k s) (update :v s))
      :map (cond-> (-> ty (update :req #(update-vals % s)) (update :opt #(update-vals % s)))
             (:map-index ty) (update :map-index s))
      :row-edit (t/row-edit (s (:input ty))
                           (mapv (fn [[op key value :as edit]] (if value [op key (s value)] edit)) (:edits ty)))
      :associated (update ty :receiver s)
      :conditional (let [inputs (mapv s (:inputs ty))]
                     (cond-> (assoc ty :inputs inputs)
                       (not= (first inputs) (first (:inputs ty))) (vary-meta dissoc ::t/operator-form)))
      (:union :merge) (update ty :types #(mapv s %))
      ty)))

(defn- opening [all kind]
  (when-not (= :all (:t all)) (throw (ex-info "Expected all type" {:type all})))
  (let [vars (mapv #(assoc % :t kind :id (gensym (name kind))) (:binders all))]
    {:type (substitute (:body all) (zipmap (map :id (:binders all)) vars))
     :vars vars :constraints []}))

(defn instantiate [all] (opening all :ivar))
(defn open-rigid [all] (:type (opening all :rigid)))

(defn constrain
  "Append actual <: expected, preserving caller provenance."
  [state actual expected origin & [mismatch]]
  (update state :constraints conj
          (cond-> {:left actual :right expected :origin origin :path []}
            mismatch (assoc :mismatch mismatch))))

(defn- children [ty]
  (case (:t ty)
    :brand [(:base ty)]
    (:atom :volatile) [(:of ty)]
    :coll (cond-> (or (:items ty) [(:of ty)]) (:entry-map ty) (conj (:entry-map ty)))
    :map-of [(:k ty) (:v ty)]
    :fn (mapcat #(concat (:params %) [(:ret %)] (when (:rest %) [(:rest %)])) (:arities ty))
    (:union :merge) (:types ty)
    :map (concat (vals (:req ty)) (vals (:opt ty))
                 (when-let [index (:map-index ty)] [(:k index) (:v index)]))
    :row-edit (cons (:input ty) (keep #(nth % 2 nil) (:edits ty)))
    :associated [(:receiver ty)]
    :conditional (:inputs ty)
    []))

(defn- uncertain? [ty]
  (or (#{:unknown :any :ivar :var :all} (:t ty)) (some uncertain? (children ty))))

(defn- observed-row? [ty]
  (and (not (t/assumption ty))
       (not-any? #(#{:ivar :var :all} (:t %)) (tree-seq (comp seq children) children ty))
       (case (:t ty)
         (:map :map-of) true
         :prim (= :map (:name ty))
         :union (every? observed-row? (:types ty))
         false)))

(defn- lower-candidate? [variable type]
  (or (not (uncertain? type)) (and (:row-var? variable) (observed-row? type))))

(defn- opaque?
  "Contains unknown/any or an unopened variable: no evidence, unlike an ivar."
  [ty]
  (or (#{:unknown :any :var :all} (:t ty)) (some opaque? (children ty))))

(defn- ivars-in [ty]
  (if (= :ivar (:t ty)) #{(:id ty)} (into #{} (mapcat ivars-in (children ty)))))

(defn- lower-bounded-ivars
  "Variables a source could give a lower bound to through this target: the ones
  in output positions. Callback parameters only constrain a variable from above."
  [ty positive?]
  (case (:t ty)
    :ivar (if positive? #{(:id ty)} #{})
    :fn (into #{} (mapcat (fn [a]
                            (concat (mapcat #(lower-bounded-ivars % (not positive?))
                                            (concat (:params a) (when (:rest a) [(:rest a)])))
                                    (lower-bounded-ivars (:ret a) positive?)))
                          (:arities ty)))
    (into #{} (mapcat #(lower-bounded-ivars % positive?) (children ty)))))

(defn- absorb-literals
  "0 | int? is int?: a literal next to its own primitive adds nothing."
  [ty]
  (if-not (= :union (:t ty)) ty
    (let [prims (set (map t/strip (filter #(= :prim (:t %)) (:types ty))))]
      (apply t/union (remove #(and (= :lit (:t %)) (prims (t/lit-prim (:val %)))) (:types ty))))))

(defn- fixed? [ty]
  (and (= :fn (:t ty)) (= 1 (count (:arities ty)))
       (let [a (first (:arities ty))] (and (vector? (:params a)) (:ret a) (not (:rest a)) (not (:kwargs a))))))

(defn- normalize
  "Expand env :specs entries without trusting resolve-t's permissive unknown fallback.
  Both structural descent and reference expansion consume budget; seen is per branch.
  fuel (a volatile) bounds the total number of visited nodes of one solve: shared
  named maps expand as a tree, so depth alone does not bound the work."
  [env ty budget seen fuel]
  (let [ty (t/effective-type env ty)
        step #(normalize env % (dec budget) seen fuel)]
    (cond
      (neg? budget) (assoc t/unknown :solver-reason :depth)
      (neg? (vswap! fuel dec)) (assoc t/unknown :solver-reason :size)
      (= :ref (:t ty))
      (let [k (:name ty)]
        (cond
          (contains? seen k) (assoc t/unknown :solver-reason :ref-cycle)
          (nil? (get-in env [:specs k :type])) (assoc t/unknown :solver-reason :missing-ref)
          :else (cond-> (t/with-assumption (normalize env (get-in env [:specs k :type])
                                                      (dec budget) (conj seen k) fuel)
                                         (t/assumption ty))
                  (::t/unchecked-contract (meta ty)) (vary-meta assoc ::t/unchecked-contract true))))
      :else
      (case (:t ty)
        :brand (assoc ty :base (step (t/brand-base env ty)))
        (:atom :volatile) (update ty :of step)
        :coll (cond-> (if (:items ty)
                        (let [items (mapv step (:items ty))]
                          (assoc ty :items items :of (apply t/union items)))
                        (update ty :of step))
                (:entry-map ty) (update :entry-map step))
        :map-of (-> ty (update :k step) (update :v step))
        :map (cond-> (-> ty (update :req #(update-vals % step)) (update :opt #(update-vals % step)))
               (:map-index ty) (update :map-index step))
        :row-edit (if (t/symbolic-row? ty)
                    (t/row-edit (step (:input ty))
                                (mapv (fn [[op key value :as edit]]
                                        (if value [op key (step value)] edit)) (:edits ty)))
                    (step (t/resolve-t env ty)))
        :associated (if (#{:var :ivar :rigid} (:t (:receiver ty)))
                      ty
                      (step (t/resolve-t env ty)))
        :conditional (update ty :inputs #(mapv step %))
        :fn (update ty :arities #(mapv (fn [a]
                                       (cond-> (-> a (update :params (fn [ps] (mapv step ps)))
                                                   (update :ret step))
                                         (:rest a) (update :rest step)
                                         (:kwargs a) (update :kwargs step))) %))
        (:union :merge) (update ty :types #(mapv step %))
        ty))))

(defn- normalize-constraint [env c budget fuel]
  (-> c (update :left #(normalize env % budget #{} fuel))
        (update :right #(normalize env % budget #{} fuel))))

(defn- index-obligations [source target index child]
  (let [source-index (if (= :map-of (:t source)) source (:map-index source))
        fields (remove (fn [[key value]]
                         (or (= t/never value)
                             (contains? (:req target) key)
                             (contains? (:opt target) key)))
                       (concat (:req source) (:opt source)))
        entries (mapcat (fn [[key value]]
                          [(child (t/lit key) (:k index) [:entry-key key])
                           (child value (:v index) [:entry-value key])])
                        fields)]
    (concat entries
            (cond
              (= 0 (:max-count source-index)) []
              source-index [(child (:k source-index) (:k index) :index-key)
                            (child (:v source-index) (:v index) :index-value)]
              (:complete-keys? source) []
              :else [(assoc (child t/unknown index :index) :failure :key-presence)]))))

(defn- obligations [c budget]
  (let [{l :left r :right path :path} c
        child (fn [a b p] (assoc c :left a :right b :path (conj path p)))
        recur-all (fn [cs] (mapcat #(obligations % (dec budget)) cs))]
    (cond
      (or (:failure c) (:mismatch c)) [c]
      (neg? budget) [(assoc c :failure :depth)]
      (or (:row-assignment? c) (:shape-check c)) [c]
      (or (= :ivar (:t l)) (= :ivar (:t r))) [c]
      (= :union (:t l)) (recur-all (map-indexed #(child %2 r [:union %1]) (:types l)))
      ;; l <: (closed... | alternative-with-a-variable), e.g. (s/nilable a).
      ;; Proved by the closed part: nothing left. Definitely outside it and one
      ;; open alternative: it must fit that one, which yields its lower bound.
      ;; Anything else needs disjunctive search: not checked, never a mismatch.
      (and (= :union (:t r)) (some #(seq (ivars-in %)) (:types r)) (not (opaque? l)))
      (let [{open true closed false} (group-by #(boolean (seq (ivars-in %))) (:types r))
            closed-status (cond
                            ;; a failed reference expansion is not a top type
                            (some opaque? closed) :inconclusive
                            (seq closed)
                            (:status (binding [t/*strict-shapes* true]
                                       (t/sub-result {} l (apply t/union closed)))))]
        (cond
          (= :proved closed-status) []
          (and (= 1 (count open)) (contains? #{nil :mismatch} closed-status))
          (recur-all [(child l (first open) [:union-right])])
          :else [(assoc c :failure :unsupported)]))
      (and (= :map (:t l) (:t r)))
      (concat
       (when (or (:exact-keys? r) (length/constrained? r))
         [(assoc c :shape-check :map)])
       (mapcat (fn [[k v]]
                 (if (contains? (:req l) k)
                   (recur-all [(child (get-in l [:req k]) v [:key k])])
                   [(assoc (child t/never v [:key k]) :mismatch :missing-required-key)]))
               (:req r))
       (mapcat (fn [[k v]]
                 (when-let [actual (or (get (:req l) k) (get (:opt l) k)
                                       (when-let [index (:map-index l)] (t/map-of-entry {} index k)))]
                   (recur-all [(child actual v [:key k])])))
               (:opt r))
       (when-let [index (:map-index r)]
         (recur-all (index-obligations l r index child))))
      (and (#{:map :map-of} (:t l)) (= :map-of (:t r)))
      (concat
       (when (length/constrained? r) [(assoc c :shape-check :map)])
       (recur-all (index-obligations l r r child)))
      (and (= (:t l) (:t r)) (t/cell-classes (:t l))
           (or (seq (ivars-in (:of l))) (seq (ivars-in (:of r)))))
      (cons (assoc c :shape-check :cell)
            (recur-all [(assoc (child (:of l) (:of r) :content) :invariant? true)
                        (assoc (child (:of r) (:of l) :content) :invariant? true)]))
      ;; Right unions need disjunctive search; leave them to concrete subtyping.
      (and (= :coll (:t l) (:t r))
           (or (= (:kind l) (:kind r)) (= :sequential (:kind r))
               (and (nil? (:kind r)) (nil? (:items r))))
           (or (nil? (:items r)) (:items l) (length/constrained? l)))
      (let [kind-status (when (= :sequential (:kind r)) (t/sequence-kind-status l r))
            list-status (t/list-kind-status l r)]
        (cond
          (not (length/subset? l r))
          [(assoc c :mismatch (if (:items r) :tuple-length :collection-length))]
          (length/repeated-item? l r)
          [(assoc c :mismatch :collection-distinctness)]
          (or (= :mismatch kind-status) (= :mismatch list-status)) [(assoc c :mismatch :sequence-kind)]
          (or (= :inconclusive kind-status) (= :inconclusive list-status)) [(assoc c :failure :sequence-kind)]
          (:items r)
          (recur-all (map-indexed #(child (get (:items l) %1 (:of l)) %2 [:index %1]) (:items r)))
          (= 0 (:max-count l)) []
          :else (recur-all [(child (:of l) (:of r) :of)])))
      (and (fixed? l) (fixed? r)
           (= (count (:params (first (:arities l)))) (count (:params (first (:arities r))))))
      (let [a (first (:arities l)) b (first (:arities r))]
        (recur-all (concat (map-indexed #(child %2 (nth (:params a) %1) [:param %1]) (:params b))
                           [(child (:ret a) (:ret b) :ret)])))
      ;; Two single fixed arities of different length can never be compatible.
      (and (fixed? l) (fixed? r)) [(assoc c :mismatch :arity)]
      :else [c])))

(defn- supported? [env ty]
  (and (contains? #{:prim :class :lit :nil :some :never :rigid :coll :union :fn :map :map-of :brand :atom :volatile
                   :direct-protocol :row-edit :associated :associated-source :conditional} (:t ty))
       (or (not= :class (:t ty)) (contains? (:source-class-names env) (:name ty)) (some? (t/load-class (:name ty))))
       (or (not= :fn (:t ty)) (fixed? ty))
       (every? #(supported? env %) (children ty))))

(defn- disagrees-with-generic-container? [env actual expected]
  (when (and (seq (ivars-in expected))
             (or (#{:lit :nil :map :map-of :atom :volatile} (:t actual))
                 (and (= :class (:t actual)) (some #{(:name actual)} (vals t/cell-classes)))
                 (and (= :coll (:t actual)) (:kind actual))
                 (and (= :prim (:t actual)) (not= :coll (:name actual)))))
    (let [outer (case (:t expected)
                  (:map :map-of) (t/prim :map)
                  (:atom :volatile) (t/class-type (t/cell-classes (:t expected)))
                  :coll (when (#{:vector :set :seq} (:kind expected)) (t/prim (:kind expected)))
                  nil)]
      (and outer (= :mismatch (:status (t/sub-result env actual outer)))))))

(defn- evidence [env c]
  (let [a (:left c) b (:right c)]
    (cond
      (:failure c) (assoc c :status :inconclusive :reasons #{(:failure c)})
      (:mismatch c) (assoc c :status :mismatch :reasons #{(:mismatch c)})
      (= :map (:shape-check c)) (merge c (t/map-shape-result a b))
      ;; A declared any?/t/unknown target is top: everything fits. An unknown made
      ;; by a failed reference expansion carries :solver-reason and stays unproved.
      (and (#{:any :unknown} (:t b)) (not (:solver-reason b)))
      (assoc c :status :proved :reasons #{})
      (and (:row-assignment? c) (observed-row? a) (observed-row? b))
      (merge c (binding [t/*strict-shapes* true] (t/sub-result env a b)))
      (disagrees-with-generic-container? env a b)
      (assoc c :status :mismatch :reasons #{:argument-shape})
      (or (uncertain? a) (uncertain? b))
      (assoc c :status :inconclusive
             :reasons (into #{:unresolved}
                            (keep :solver-reason (mapcat #(tree-seq (comp seq children) children %) [a b]))))
      (or (not (supported? env a)) (not (supported? env b)))
      (assoc c :status :inconclusive :reasons #{:unsupported})
      ;; Strict shapes: vector? says nothing about elements at any depth, so it
      ;; is never proof of (s/coll-of T), also below a union or a map field.
      :else (merge c (binding [t/*strict-shapes* true] (t/sub-result env a b))))))

(defn- bound-evidence [env c]
  (let [result (evidence env c)
        declared (:right c)
        checked? (fn checked? [ty]
                   (and (not (::t/unchecked-contract (meta ty)))
                        (not (t/assumption ty))
                        (every? checked? (children ty))))]
    (cond
      (not (and (checked? (:left c)) (checked? declared)))
      (assoc c :status :inconclusive :reasons #{:unchecked-bound})
      (and (:row-bound? c) (observed-row? (:left c)))
      (merge c (t/contract-sub-result env (:left c) declared))
      (not= :proved (:status result)) result
      :else (merge c (t/contract-sub-result env (:left c) declared)))))

(defn solve
  "Solve a snapshot; unresolved variables remain variables, never arbitrary unknown.
  :budget in state (default 12) bounds reference normalization and decomposition.
  Named refs use env [:specs name :type]; missing/cyclic/deep refs are inconclusive.
  Keys maps require target required keys in source :req; present optional fields and
  required fields are covariant. Closed maps also check the key set. Known mutable
  cell content pins an invariant variable before checking ordinary lower bounds. Returns partial
  substitution even on failure; final substituted evidence is normalized again.
  :max-nodes in state (default 50000) bounds the total expansion work; beyond it
  the result is inconclusive (:size). :uncertain is the set of variable ids whose
  candidate may be incomplete (an unknown/any lower bound, or evidence hidden in
  an undecomposed target): callers must not use those candidates as types."
  [env state]
  (let [budget (get state :budget 12)
        fuel (volatile! (get state :max-nodes 50000))
        cs (mapv (fn [c]
                   (cond-> c (and (= :ivar (get-in c [:right :t])) (get-in c [:right :row-var?]))
                     (assoc :row-assignment? true)))
                 (mapcat #(obligations (normalize-constraint env % budget fuel) budget) (:constraints state)))
        vars (:vars state)
        ;; Repeated propagation resolves acyclic links without mutating the state.
        sub (loop [sub {} n (inc (count vars))]
              (let [next-sub
                    (reduce (fn [acc v]
                              (let [low (for [c cs
                                              :when (and (not (:failure c)) (not (:mismatch c))
                                                         (= (:id v) (get-in c [:right :id]))
                                                         (= :ivar (get-in c [:right :t])))
                                              :let [value (substitute (:left c) acc)]
                                              :when (lower-candidate? v value)]
                                          [c value])
                                      fixed (filter (comp :invariant? first) low)
                                      good (map second (or (seq fixed) low))]
                                  (if (seq good) (let [candidate (absorb-literals (apply t/union good))
                                          canonical (if (= :union (:t candidate))
                                                      (update candidate :types #(vec (sort-by pr-str %))) candidate)]
                                      (assoc acc (:id v) canonical)) acc))) sub vars)]
                (if (or (zero? n) (= next-sub sub)) next-sub (recur next-sub (dec n)))))
        direct (into #{} (mapcat (fn [c]
                                   (let [r (:right c)]
                                     (when-not (:shape-check c)
                                       (if (= :ivar (:t r))
                                         (when (or (:failure c) (and (opaque? (:left c))
                                                                    (not (and (:row-var? r) (observed-row? (:left c))))))
                                           [(:id r)])
                                         (lower-bounded-ivars r true))))) cs))
        deps (reduce (fn [m c]
                       (if (and (= :ivar (get-in c [:right :t])) (not (:mismatch c)))
                         (update m (get-in c [:right :id]) (fnil into #{}) (ivars-in (:left c)))
                         m)) {} cs)
        uncertain (loop [bad direct]
                    (let [more (into bad (for [[v ws] deps
                                               :when (some #(or (bad %) (not (contains? sub %))) ws)] v))]
                      (if (= more bad) bad (recur more))))
        check (fn [c] (map #(evidence env %)
                           (obligations (normalize-constraint env c budget fuel) budget)))
        checks (mapcat #(check (-> % (update :left substitute sub) (update :right substitute sub))) cs)
        bounds (for [v vars :when (and (get sub (:id v)) (not= :unknown (:t (:bound v))))]
                 (bound-evidence env (normalize-constraint
                                      env {:left (get sub (:id v)) :right (:bound v) :origin :bound
                                           :variable (:name v) :declared-bound (:bound v) :row-bound? (:row-var? v) :path []}
                                      budget fuel)))
        unresolved (for [v vars :when (not (contains? sub (:id v)))]
                     {:status :inconclusive :reasons #{:unresolved-variable} :variable v})
        issues (vec (remove #(= :proved (:status %)) (concat checks bounds unresolved)))
        status (cond (some #(= :mismatch (:status %)) issues) :mismatch
                     (seq issues) :inconclusive :else :proved)]
    {:status status :substitution sub :uncertain uncertain :issues issues
     :type (substitute (:type state) sub)}))
