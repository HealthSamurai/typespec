(ns typespec.contract-exports
  "Build and verify portable EDN bundles of checked public declarations."
  (:require [clojure.edn :as edn]
            [clojure.walk :as walk]
            [typespec.baseline :as baseline]
            [typespec.project-contracts :as project]
            [typespec.type-operators :as operators]
            [typespec.types :as t]))

(defn- ordered [a b]
  (compare (pr-str a) (pr-str b)))

(defn- canonical [data]
  (walk/postwalk (fn [value]
                   (cond
                     (map? value) (into (sorted-map-by ordered) value)
                     (set? value) (into (sorted-set-by ordered) value)
                     :else value))
                 data))

(defn- digest [data]
  (baseline/fingerprint (canonical (dissoc data :sha256))))

(defn bundle? [data]
  (contains? data :typespec.export/version))

(defn verify-bundle [bundle]
  (let [{:keys [namespace platform clojure declarations origins]} bundle]
    (when-not (= 1 (:typespec.export/version bundle))
      (throw (ex-info (str "unsupported extern bundle version " (:typespec.export/version bundle))
                      {:code "TSP710-01"})))
    (when-not (and (simple-symbol? namespace) (= :clj platform) (string? clojure)
                   (map? declarations) (seq declarations) (map? origins)
                   (= (set (keys declarations)) (set (keys origins)))
                   (every? #(or (qualified-keyword? %)
                                (and (qualified-symbol? %) (= (str namespace) (clojure.core/namespace %))))
                           (keys declarations))
                   (= (:sha256 bundle) (digest bundle)))
      (throw (ex-info "invalid extern bundle, ownership or SHA-256 digest"
                      {:code "TSP710-03"})))
    bundle))

(defn unbound-reference [bundle declarations]
  (let [names (keys (:declarations bundle))
        specs (select-keys (:specs declarations) (filter keyword? names))]
    (some (fn [name]
            (let [entry (get-in declarations [(if (keyword? name) :specs :vars) name])]
              (when-let [missing (first (remove #(contains? specs %)
                                               (keys (project/dependency-paths specs (:type entry)))))]
                [name missing])))
          (sort-by pr-str names))))

(defn- comparison-type [type]
  (walk/postwalk
   (fn [node]
     (if (map? node)
       (cond-> (dissoc node :as)
         (and (= :fn (:t node)) (seq (:arities node))) (dissoc :ret)
         (and (contains? node :params) (nil? (:rest node))) (dissoc :rest)
         (and (contains? node :params) (nil? (:kwargs node))) (dissoc :kwargs)
         (= :union (:t node)) (update :types #(vec (sort-by t/show %))))
       node))
   type))

(defn- incomplete? [type]
  (some (fn [node]
          (and (map? node)
               (or (#{:unknown :ivar :rigid :associated :associated-source :direct-protocol} (:t node))
                   (::t/sampled-spec (meta node))
                   (::t/unchecked-contract (meta node)))))
        ;; An unbounded binder is part of a complete rank-1 declaration.
        (tree-seq coll?
                  (fn [node]
                    (seq (if (= :all (:t node))
                           (update node :binders
                                   #(mapv (fn [binder]
                                            (cond-> binder (= :unknown (:t (:bound binder))) (dissoc :bound))) %))
                           node)))
                  type)))

(defn- portable-form [env context type]
  (when (and type (not (incomplete? type)))
    (try
      (let [form (binding [t/*cur-ns* nil] (edn/read-string (t/show type)))
            parsed (if (and (seq? form) (every? vector? form))
                     (t/parse-sig context form)
                     (t/parse-type context form))
            read-back (operators/normalize env parsed (:operator-error context))]
        (when (t/alpha-equivalent? (comparison-type type) (comparison-type read-back))
          form))
      (catch Exception _ nil))))

(defn- export-error! [entry message]
  (throw (ex-info message (merge {:code "TSP710-04"} (select-keys entry [:file :pos])))))

(defn build-bundle [env namespace config relative]
  (let [context {:brands (true? (:brands config)) :validated-specs (:validated-specs config)
                 :operator-error (fn [_ form message] (throw (ex-info message {:form form})))
                 :fail #(throw (ex-info "type has no portable representation" {:form %}))}
        specs (:specs env)
        public (sort-by key (filter (fn [[sym entry]]
                                     (and (= (str namespace) (clojure.core/namespace sym))
                                          (not (:private? entry))))
                                   (:vars env)))
        used (into (sorted-set) (mapcat #(keys (project/dependency-paths specs (:type (val %))))) public)]
    (when (empty? public)
      (export-error! nil (str "namespace " namespace " has no public signatures to export")))
    (doseq [[sym entry] public]
      (when-not (and (:parts entry) (not= false (:complete? entry)) (empty? (:contract-gaps entry))
                     (not (contains? (:typespec.check/dependency-paths env) (:file entry))))
        (export-error! entry (str "public declaration " sym " has no complete checked implementation"))))
    (let [entries (concat public (map #(vector % (get specs %)) used))
          serialized (mapv (fn [[name entry]]
                             (let [form (when (not= false (:complete? entry))
                                          (portable-form env context (:type entry)))]
                               (when-not form
                                 (export-error! entry (str "cannot export the complete type of " name)))
                               [name form (cond-> (select-keys entry [:file :pos :source])
                                            (:file entry) (update :file relative))]))
                           entries)
          bundle (canonical
                  {:typespec.export/version 1 :namespace namespace :platform :clj
                   :clojure (or (:clojure config) (clojure-version))
                   :declarations (into {} (map (fn [[name form _]] [name form])) serialized)
                   :origins (into {} (map (fn [[name _ origin]] [name origin])) serialized)})]
      (assoc bundle :sha256 (digest bundle)))))
