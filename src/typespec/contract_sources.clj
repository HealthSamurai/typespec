(ns typespec.contract-sources
  "Compare declarations without treating unknown facts as compatible contracts."
  (:require [clojure.walk :as walk]
            [typespec.types :as t]))

(defn- resolved-contract [env type normalize?]
  (let [budget (volatile! 512)
        reasons (volatile! #{})]
    (letfn [(visit-children [node active]
              (if normalize?
                (walk/walk #(resolve-node % active) identity node)
                ;; Completeness checks can stop at the first unresolved fact.
                (do (when (coll? node)
                      (reduce (fn [_ child]
                                (resolve-node child active)
                                (when (seq @reasons) (reduced nil)))
                              nil node))
                    node)))
            (resolve-node [node active]
              (if (and (map? node) (keyword? (:t node)))
                (cond
                  (neg? (vswap! budget dec))
                  (do (vswap! reasons conj :contract-budget) t/unknown)

                  (or (::t/unchecked-contract (meta node)) (::t/sampled-spec (meta node)))
                  (do (vswap! reasons conj :opaque-spec) node)

                  (= :ref (:t node))
                  (let [name (:name node)
                        entry (get-in env [:specs name])]
                    (cond
                      (contains? active name) (do (vswap! reasons conj :recursive-spec) node)
                      (nil? entry) (do (vswap! reasons conj :missing-spec) node)
                      (or (:opaque? entry) (:conflicted? entry)) (do (vswap! reasons conj :opaque-spec) node)
                      :else (resolve-node (:type entry) (conj active name))))

                  (#{:unknown :operator :ivar :rigid} (:t node))
                  (do (vswap! reasons conj :unknown) node)

                  (= :union (:t node))
                  (if normalize?
                    (apply t/union (sort-by pr-str (map #(resolve-node % active) (:types node))))
                    (do (visit-children (:types node) active) node))

                  :else (visit-children (dissoc node :as) active))
                (visit-children node active)))]
      (let [normalized (resolve-node type #{})]
        {:type normalized :reasons @reasons}))))

(defn compare-types
  "Compare written type contracts modulo named aliases and binder names."
  [env left right]
  (if (not= (nil? left) (nil? right))
    {:status :different}
    (let [a (resolved-contract env left true)
          b (resolved-contract env right true)
          reasons (into (:reasons a) (:reasons b))]
      (cond
        (seq reasons) {:status :inconclusive :reasons reasons}
        (t/alpha-equivalent? (:type a) (:type b)) {:status :equal}
        :else {:status :different}))))

(defn incomplete-type? [env type]
  (boolean (seq (:reasons (resolved-contract env type false)))))

(defn- normalized-arity [arity]
  (if (pos? (get arity :rest-min 0))
    (-> arity (update :params into (repeat (:rest-min arity) (:rest arity))) (dissoc :rest-min))
    arity))

(defn- arity-problems [env i [left right]]
  (let [left (normalized-arity left)
        right (normalized-arity right)
        prefix [:arities i]
        parameters (when (= (count (:params left)) (count (:params right)))
                     (map-indexed (fn [index [a b]] [(conj prefix :params index) a b])
                                  (map vector (:params left) (:params right))))]
    (if (or (not= (count (:params left)) (count (:params right)))
            (not= (boolean (:keyword-regex? left)) (boolean (:keyword-regex? right))))
      [{:status :different :path (conj prefix :params)}]
      (for [[path a b] (concat parameters (map #(vector (conj prefix %) (get left %) (get right %)) [:kwargs :rest :ret]))]
        (assoc (compare-types env a b) :path path)))))

(defn compare-signatures
  "Compare callable declarations, reporting the first known discrepancy before unresolved slots."
  [env left right]
  (let [arities (:arities (if (= :all (:t left)) (:body left) left))
        comparisons (cond
                      (:ret right) (map-indexed (fn [i arity]
                                                 (assoc (compare-types env (:ret arity) (:ret right))
                                                        :path [:arities i :ret])) arities)
                      (not= (:t left) (:t right)) [{:status :different :path [:arities]}]
                      (= :all (:t left)) [(compare-types env left right)]
                      (not= (count arities) (count (:arities right))) [{:status :different :path [:arities]}]
                      :else (mapcat (fn [[i declarations]] (arity-problems env i declarations))
                                    (map-indexed vector (map vector arities (:arities right)))))]
    (or (first (filter #(= :different (:status %)) comparisons))
        (first (filter #(= :inconclusive (:status %)) comparisons))
        (when (some #(-> % meta ::t/unchecked-contract) [left right])
          {:status :inconclusive :reasons #{:opaque-spec} :path [:arities]})
        {:status :equal})))
