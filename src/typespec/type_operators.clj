(ns typespec.type-operators
  "Reduce type operators against the complete declaration environment."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [typespec.types :as t])
  (:import [java.util ArrayDeque]))

(defn- fail [node code message]
  (throw (ex-info message {::failure true :code code :form (::t/operator-form (meta node))})))

(declare evaluate invalid?)

(def ^:private template-limit 256)

(defn- template-options [env origin input seen budget]
  (when (neg? (vswap! budget dec))
    (fail origin "TSP273-03" "t/template exceeded the type resolution limit"))
  (when (::t/invalid-operator (meta input))
    (fail origin nil "invalid operand"))
  (when (or (:platform input) (::t/unchecked-contract (meta input)))
    (fail origin "TSP273-02" "t/template requires a finite type of string literals"))
  (case (:t input)
    :never #{}
    :lit (if (string? (:val input))
           #{(:val input)}
           (fail origin "TSP273-02" (str "t/template expected a string literal, got " (t/show input))))
    :union (into (sorted-set) (mapcat #(template-options env origin % seen budget)) (:types input))
    :operator (recur env origin (evaluate env input seen budget) seen budget)
    :ref (let [name (:name input)
               target (get-in env [:specs name :type])]
           (cond (seen name) (fail origin "TSP273-02" (str "t/template found a cyclic reference " name))
                 target (recur env origin target (conj seen name) budget)
                 :else (fail origin "TSP273-02" (str "t/template found an undefined type " name))))
    (fail origin "TSP273-02" (str "t/template requires a finite type of string literals, got " (t/show input)))))

(defn- expand-template [env {:keys [inputs] :as node} seen budget]
  (let [options (mapv #(template-options env node % seen budget) inputs)
        append (fn [prefixes suffixes]
                 (when (> (* (count prefixes) (count suffixes)) template-limit)
                   (fail node "TSP273-03" (str "t/template exceeds " template-limit " string combinations")))
                 (into (sorted-set)
                       (for [prefix prefixes suffix suffixes]
                         (do (when (> (+ (count prefix) (count suffix)) 4096)
                               (fail node "TSP273-03" "t/template string exceeds 4096 UTF-16 units"))
                             (str prefix suffix)))))]
    (apply t/union (map t/lit (reduce append #{""} options)))))

(defn- map-shape [env origin input seen budget]
  (when (neg? (vswap! budget dec))
    (fail origin "TSP270-03" "type operator exceeded the map resolution limit"))
  (let [{::t/keys [invalid-operator shape-form shape-conflicts]} (meta input)]
    (cond
      invalid-operator (fail origin nil "invalid operand")
      shape-form (fail origin "TSP270-03" (str "expected a single s/keys shape, got " shape-form))
      (seq shape-conflicts)
      (fail origin "TSP270-03" (str "conflicting declarations for " (str/join ", " shape-conflicts)))
      :else
      (case (:t input)
        :map input
        :operator (recur env origin (evaluate env input seen budget) seen budget)
        :ref (let [name (:name input)
                   target (get-in env [:specs name :type])]
               (cond
                 (seen name) (fail origin "TSP270-03" (str "cyclic map reference " name))
                 target (recur env origin target (conj seen name) budget)
                 :else (fail origin "TSP270-03" (str "undefined map type " name))))
        (fail origin "TSP270-03" (str "expected a single s/keys shape, got " (t/show input)))))))

(defn- mapped-branches [env origin input seen budget]
  (when (neg? (vswap! budget dec))
    (fail origin "TSP271-03" "t/map-fields exceeded the source shape limit"))
  (let [{::t/keys [invalid-operator unchecked-contract shape-conflicts]} (meta input)]
    (cond
      invalid-operator (fail origin nil "invalid operand")
      (or unchecked-contract (:platform input) (seq shape-conflicts))
      (fail origin "TSP271-02" "t/map-fields requires known source shapes")
      :else
      (case (:t input)
        :never []
        :map [input]
        :union (into [] (mapcat #(mapped-branches env origin % seen budget)) (:types input))
        :operator (recur env origin (evaluate env input seen budget) seen budget)
        :ref (let [name (:name input)
                   target (get-in env [:specs name :type])]
               (cond (seen name) (fail origin "TSP271-02" (str "t/map-fields found a cyclic reference " name))
                     target (recur env origin target (conj seen name) budget)
                     :else (fail origin "TSP271-02" (str "t/map-fields found an undefined type " name))))
        (fail origin "TSP271-02" (str "t/map-fields requires a finite map shape, got " (t/show input)))))))

(defn- mapped-type [form key field]
  (walk/postwalk (fn [node]
                   (case (when (map? node) (:t node))
                     :mapped-value field
                     :mapped-key (t/lit key)
                     :union (vary-meta (apply t/union (:types node)) merge (meta node))
                     node))
                 form))

(defn- map-fields [env {:keys [input mappings presence] :as node} seen budget]
  (let [targets (frequencies (map :to mappings))
        collisions (sort (keep (fn [[key n]] (when (> n 1) key)) targets))
        branches (mapped-branches env node input seen budget)
        branch-limit 256]
    (when (seq collisions)
      (fail node "TSP271-02" (str "t/map-fields maps multiple fields to " (str/join ", " collisions))))
    (when (or (> (count mappings) branch-limit) (> (* (count mappings) (count branches)) branch-limit))
      (fail node "TSP271-03" (str "t/map-fields exceeds " branch-limit " field transformations")))
    (apply t/union
           (for [{:keys [req opt]} branches, :let [fields (merge opt req)]]
             (reduce (fn [shape {:keys [from to type]}]
                       (when-not (contains? fields from)
                         (fail node "TSP271-02" (str "t/map-fields has no declared source field " from " in "
                                                     (pr-str (vec (sort-by pr-str (clojure.core/keys fields)))))))
                       (let [part (case presence
                                    :optional :opt
                                    :required :req
                                    :preserve (if (contains? req from) :req :opt))]
                         (assoc-in shape [part to] (mapped-type type from (get fields from)))))
                     {:t :map :req {} :opt {}} mappings)))))

(defn- conditional-input [env origin input seen budget visit]
  (when (neg? (vswap! budget dec))
    (fail origin "TSP272-03" (str (:operator origin) " exceeded the type resolution limit")))
  (when (::t/invalid-operator (meta input))
    (fail origin nil "invalid operand"))
  (when (or (::t/unchecked-contract (meta input)) (:platform input) (t/assumption input)
            (#{:unknown :any :var :ivar :rigid :all} (:t input)))
    (fail origin "TSP272-02" (str (:operator origin) " has an unresolved operand " (t/show input))))
  (case (:t input)
    :operator (recur env origin (evaluate env input seen budget) seen budget visit)
    :ref (let [name (:name input)
               target (get-in env [:specs name :type])]
           (cond (seen name) (fail origin "TSP272-02" (str (:operator origin) " found a cyclic reference " name))
                 target (recur env origin target (conj seen name) budget visit)
                 :else (fail origin "TSP272-02" (str (:operator origin) " found an undefined type " name))))
    (visit input seen)))

(defn- closed-operand [env node input seen budget]
  (letfn [(expand [ty active]
            (if (and (map? ty) (keyword? (:t ty)))
              (conditional-input env node ty active budget walk-type)
              (walk-type ty active)))
          (walk-type [x active]
            (walk/walk #(expand % active) identity x))]
    (expand input seen)))

(defn- choose-subtype [env {:keys [inputs] :as node} seen budget]
  (let [[input bound yes no] inputs]
    (when (or (invalid? yes) (invalid? no)) (fail node nil "invalid branch"))
    (if (= :var (:t input))
      {:t :conditional :inputs [input (closed-operand env node bound seen budget) yes no]}
      (let [{:keys [status reasons]} (t/contract-sub-result env
                                                            (closed-operand env node input seen budget)
                                                            (closed-operand env node bound seen budget))]
      (case status
        :proved yes
        :mismatch no
        (fail node "TSP272-02" (str "t/if-sub cannot prove containment ("
                                   (str/join ", " (sort (map name reasons))) ")")))))))

(defn- component-of [env {:keys [operator inputs] :as node} seen budget]
  (letfn [(project [ty active]
            (conditional-input env node ty active budget visit))
          (visit [{:keys [t types of arities] :as ty} active]
            (case t
              :never t/never
              :union (apply t/union (map #(project % active) types))
              (or (case operator
                    t/element-of (when (= :coll t) of)
                    t/return-of (when (and (= :fn t) (seq arities) (every? :ret arities))
                                  (apply t/union (map :ret arities))))
                  (fail node "TSP272-02"
                        (str operator " requires "
                             (case operator t/element-of "a collection with known elements"
                                            t/return-of "an explicit function signature")
                             ", got " (t/show ty))))))]
    (project (first inputs) seen)))

(defn- map-operator [env {:keys [operator input keys] :as node} seen budget]
  (let [{:keys [req opt] :as source} (map-shape env node input seen budget)
        fields (merge req opt)
        missing (remove #(contains? fields %) keys)
        ordered (sort-by pr-str (clojure.core/keys fields))]
    (when (seq missing)
      (fail node "TSP270-02" (str operator " refers to undeclared "
                                  (str/join ", " missing) "; declared keys: " (pr-str (vec ordered)))))
    (case operator
      t/pick (assoc source :req (select-keys req keys) :opt (select-keys opt keys))
      t/omit (assoc source :req (apply dissoc req keys) :opt (apply dissoc opt keys))
      t/partial (assoc source :req {} :opt (merge opt req))
      t/exact (-> source
                  (assoc :complete-keys? true :exact-keys? true)
                  (dissoc :map-index :unchecked-extra-keys?))
      t/keys-of (apply t/union (map t/lit ordered))
      t/get (let [key (first keys)]
              (or (get req key) (t/union (get opt key) t/nil-t))))))

(defn- evaluate [env {:keys [operator] :as node} seen budget]
  (let [result (case operator
                 t/template (expand-template env node seen budget)
                 t/map-fields (map-fields env node seen budget)
                 t/if-sub (choose-subtype env node seen budget)
                 (t/element-of t/return-of) (component-of env node seen budget)
                 (map-operator env node seen budget))
        references (into (t/type-references node) (::t/referenced-specs (meta result)))]
    (cond-> (vary-meta result merge (meta node))
      (seq references) (vary-meta assoc ::t/referenced-specs references))))

(defn- generic-bound-issue [env bound]
  (let [budget (volatile! 256)]
    (letfn [(visit [form active]
              (cond
                (and (map? form) (keyword? (:t form)))
                (let [{:keys [t name]} form]
                  (cond
                    (neg? (vswap! budget dec)) "resolution limit exceeded"
                    (::t/invalid-operator (meta form)) nil
                    (or (::t/unchecked-contract (meta form)) (t/assumption form)
                        (#{:any :unknown :var :all :operator} t)) "the bound includes an unchecked type"
                    (= :ref t) (cond
                                 (active name) (str "cyclic bound reference " name)
                                 (get-in env [:specs name :type])
                                 (visit (get-in env [:specs name :type]) (conj active name))
                                 :else (str "undefined bound type " name))
                    (= :direct-protocol t) (when-not (t/direct-protocol-obligations env name)
                                             (str "no stable direct protocol declaration for " name))
                    (= :associated-source t)
                    (when-not (t/associated-slot? env (:protocol form) (:slot form))
                      (str "no declared associated slot " (:slot form) " in " (:protocol form)))
                    :else (some #(visit % active) (vals form))))
                (coll? form) (some #(visit % active) form)))]
      (when-not (= :unknown (:t bound))
        (visit bound #{})))))

(defn- normalize-binders [env type report!]
  (let [binders (mapv (fn [{:keys [name bound] :as binder}]
                        (if-let [issue (generic-bound-issue env bound)]
                          (do (report! "TSP231-01" (::t/bound-form (meta binder)) (str "generic bound " name ": " issue))
                              (assoc binder :bound (with-meta t/unknown {::t/invalid-operator true})))
                          binder))
                      (:binders type))
        bounds (into {} (map (juxt :id :bound)) binders)
        body (walk/postwalk
              (fn [node]
                (case (:t node)
                  :row-edit
                  (let [bound (get bounds (get-in node [:input :id]))]
                    (cond
                      (invalid? bound) (with-meta t/unknown {::t/invalid-operator true})
                      (= :proved (:status (t/contract-sub-result env (or bound t/unknown) (t/prim :map)))) node
                      :else (do (report! "TSP311-01" (::t/row-form (meta node)) "row operations require a proven map bound")
                                (with-meta t/unknown {::t/invalid-operator true}))))
                  :associated
                  (let [bound (get bounds (get-in node [:receiver :id]))
                        target (assoc (select-keys node [:protocol :slot]) :t :associated-source)]
                    (cond
                      (invalid? bound) (with-meta t/unknown {::t/invalid-operator true})
                      (= :proved (:status (t/contract-sub-result env (or bound t/unknown) target))) node
                      :else (do (report! "TSP232-01" (::t/associated-form (meta node))
                                        "symbolic associated type requires a matching t/associated-source bound")
                                (with-meta t/unknown {::t/invalid-operator true}))))
                  node))
              (:body type))
        invalid-parameter (fn [part]
                            (walk/postwalk (fn [node]
                                             (if (= :conditional (:t node))
                                               (do (report! "TSP272-01" (::t/operator-form (meta node))
                                                            "a deferred t/if-sub is supported in generic results")
                                                   (with-meta t/unknown {::t/invalid-operator true}))
                                               node))
                                           part))
        body (update body :arities #(mapv (fn [arity]
                                            (cond-> (update arity :params (fn [params] (mapv invalid-parameter params)))
                                              (:rest arity) (update :rest invalid-parameter)))
                                          %))
        row-ids (into #{} (keep #(when (= :row-edit (:t %)) (get-in % [:input :id]))) (tree-seq coll? seq body))]
    (assoc type :binders (mapv #(cond-> % (row-ids (:id %)) (assoc :row-var? true)) binders) :body body)))

(defn- checked-evaluation [env node report!]
  (try
    (evaluate env node #{} (volatile! (if (= 't/template (:operator node)) 512 256)))
    (catch clojure.lang.ExceptionInfo e
      (let [{::keys [failure] :keys [code form]} (ex-data e)]
        (when-not failure (throw e))
        (when code (report! code form (ex-message e)))
        (with-meta t/unknown {::t/invalid-operator true})))))

(defn materialize-conditionals [env type report!]
  (walk/postwalk
   (fn [node]
     (if (and (= :conditional (:t node)) (not (#{:var :ivar :rigid} (:t (first (:inputs node))))))
       (let [evaluated (checked-evaluation env (assoc node :operator 't/if-sub) report!)]
         (vary-meta evaluated dissoc ::t/operator-form))
       node))
   type))

(defn normalize
  "Resolve operators in a type. Other references, including recursive field types, stay symbolic.
  report! receives a diagnostic code, the original form, and a message."
  [env ty report!]
  (walk/postwalk
   (fn [node]
     (case (when (map? node) (:t node))
       :all (normalize-binders env node report!)
       :associated
       (if (= :var (get-in node [:receiver :t]))
         node
         (let [output (t/resolve-t env node)]
           (if (some #(contains? (t/unknown-origins output) %) [:missing-associated-type :cyclic-associated-type])
             (do (report! "TSP232-01" (::t/associated-form (meta node))
                          (str "no associated type " (:slot node) " in " (:protocol node) " for " (t/show (:receiver node))))
                 (with-meta t/unknown {::t/invalid-operator true}))
             output)))
       :operator
       (checked-evaluation env node report!)
       :union (let [alts (:types node)
                    reduced (vary-meta (apply t/union alts) merge (meta node))]
                (cond-> reduced
                  (some #(-> % meta ::t/invalid-operator) alts) (vary-meta assoc ::t/invalid-operator true)))
       node))
   ty))

(defn invalid?
  "Whether a normalized type contains a failed operator recovery."
  [ty]
  (cond
    (::t/invalid-operator (meta ty)) true
    (not (coll? ty)) false
    :else
    (let [pending (ArrayDeque.)]
      (loop [children (seq ty)]
        (if children
          (let [node (first children)]
            (if (::t/invalid-operator (meta node))
              true
              (if-let [nested (when (coll? node) (seq node))]
                (do (.push pending children) (recur nested))
                (recur (next children)))))
          (if-let [siblings (.poll pending)]
            (recur (next siblings))
            false))))))
