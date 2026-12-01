(ns typespec.associated
  "Type-only associated slots for project-owned nominal protocol implementations."
  (:require [clojure.walk :as walk]
            [typespec.type-operators :as operators]
            [typespec.types :as t]))

(def ^:private config-site
  {:file "typespec.edn" :pos {:row 1 :col 1 :end-row 1 :end-col 1}})

(defn- issue [message]
  (assoc config-site :code "TSP232-01" :severity :error :message message))

(defn- context [env protocol report!]
  {:ns (symbol (namespace protocol))
   :imports (get-in env [:source-class-imports :qualified])
   :fail #(report! (str "not a type: " (pr-str %)))
   :operator-error (fn [_ _ message] (report! message))})

(defn- read-type [env protocol form report!]
  (let [failed? (volatile! false)
        report! (fn [message] (vreset! failed? true) (report! message))
        type (t/parse-type (context env protocol report!) form)]
    (when-not @failed? type)))

(defn- declarations [env config report!]
  (if (and (map? config) (<= (count config) 256))
    (into {}
          (keep (fn [[protocol declaration]]
                  (if (and (qualified-symbol? protocol)
                           (t/direct-protocol-obligations env protocol)
                           (map? declaration) (every? #{:slots :methods} (keys declaration))
                           (map? (:slots declaration)) (seq (:slots declaration))
                           (map? (get declaration :methods {}))
                           (<= (count (:slots declaration)) 256) (<= (count (:methods declaration)) 256))
                    [protocol declaration]
                    (do (report! (str "invalid associated declaration for " (pr-str protocol))) nil))))
          (sort-by (comp pr-str key) config))
    (do (report! ":associated-types must map at most 256 qualified protocols to declarations") {})))

(defn- slot-declarations [env declarations report!]
  (let [entries (for [[protocol {:keys [slots]}] declarations
                      [slot implementations] (sort-by (comp pr-str key) slots)]
                  [protocol slot implementations])
        checked (keep (fn [[protocol slot implementations]]
                        (if (and (keyword? slot) (map? implementations) (seq implementations)
                                 (<= (count implementations) 256))
                          [protocol slot implementations]
                          (do (report! (str "invalid associated slot " slot " in " protocol)) nil)))
                      entries)
        slots (for [[protocol slot implementations] checked
                    [receiver form] (sort-by (comp pr-str key) implementations)]
                [protocol slot receiver form])]
    (if (> (count (take 257 slots)) 256)
      (do (report! ":associated-types exceeds 256 receiver bindings") {})
      (into {}
            (keep (fn [[protocol slot receiver form]]
                    (let [class (str receiver)
                          label (str protocol " " slot " for " receiver)
                          required {:t :direct-protocol :name protocol}]
                      (if (and (simple-symbol? receiver) (contains? (:source-class-names env) class)
                               (= :proved (:status (t/contract-sub-result env (t/class-type class) required))))
                        (when-let [type (read-type env protocol form #(report! (str label ": " %)))]
                          [[protocol slot class] type])
                        (do (report! (str label " needs a project class with a complete direct implementation")) nil)))))
            slots))))

(defn- resolve-slots [env slots report!]
  (let [memo (volatile! {})
        budget (volatile! 8192)]
    (letfn [(resolve-slot [key active]
              (cond
                (contains? @memo key) (get @memo key)
                (active key) (throw (ex-info (str "cyclic associated type " (pr-str key)) {}))
                (>= (count active) 64) (throw (ex-info "associated type resolution exceeded 64 nested references" {}))
                :else
                (if-let [source (get slots key)]
                  (let [active (conj active key)
                        rewrite (fn [node]
                                  (when (and (map? node) (:t node) (neg? (vswap! budget dec)))
                                    (throw (ex-info "associated type resolution exceeded 8192 type nodes" {})))
                                  (if (= :associated (:t node))
                                    (resolve-slot [(:protocol node) (:slot node)
                                                   (t/associated-receiver-class (:receiver node))] active)
                                    node))
                        type (operators/normalize env (walk/postwalk rewrite source)
                                                  (fn [_ _ message] (throw (ex-info message {}))))]
                    (when (or (operators/invalid? type)
                              (some #(or (#{:unknown :any :var :ivar :rigid :all} (:t %))
                                         (::t/unchecked-contract (meta %)))
                                    (tree-seq coll? seq type))
                              (not= :proved (:status (t/contract-sub-result env type type))))
                      (throw (ex-info "associated type must have a complete concrete declaration" {})))
                    (vswap! memo assoc key type)
                    type)
                  (throw (ex-info (str "no associated declaration for " (pr-str key)) {})))))]
      (reduce (fn [registry key]
                (try
                  (assoc-in registry key (assoc config-site :type (resolve-slot key #{})))
                  (catch clojure.lang.ExceptionInfo e
                    (report! (str (pr-str key) ": " (ex-message e)))
                    registry)))
              {} (sort-by pr-str (keys slots))))))

(defn read-declarations [env config]
  (if (nil? config)
    {:registry {} :declarations {} :diagnostics []}
    (let [diagnostics (atom [])
          report! #(swap! diagnostics conj (issue %))
          declarations (declarations env config report!)
          slots (slot-declarations env declarations report!)
          registry (resolve-slots env slots report!)]
      {:registry registry :declarations declarations :diagnostics @diagnostics})))

(defn- method-shape? [protocol arities type]
  (let [[binder & extra] (:binders type)
        bound (:bound binder)
        clauses (get-in type [:body :arities])]
    (and (= :all (:t type)) binder (empty? extra)
         (= :associated-source (:t bound)) (= protocol (:protocol bound))
         (= arities (set (map (comp count :params) clauses)))
         (every? (fn [{:keys [params rest kwargs]}]
                   (and (nil? rest) (nil? kwargs) (= (:id binder) (:id (first params)))))
                 clauses))))

(defn method-contracts [env declarations fdefs]
  (let [diagnostics (atom [])
        vars (into {}
                   (keep (fn [[protocol method form]]
                           (let [{:keys [var arities file pos]} (get-in env [:protocols protocol method])
                                 label (str protocol "/" method)
                                 report! (fn [message]
                                           (swap! diagnostics conj
                                                  (cond-> (issue (str label ": " message))
                                                    file (assoc :related [{:file file :pos pos :message "protocol method declaration"}]))))]
                             (cond
                               (nil? var) (do (report! "no declared protocol method") nil)
                               (contains? fdefs var) (do (report! "method already has an s/fdef") nil)
                               :else
                               (when-let [type (read-type env protocol form report!)]
                                 (let [type (operators/normalize env type (fn [_ _ message] (report! message)))]
                                   (cond
                                     (operators/invalid? type) nil
                                     (method-shape? protocol arities type)
                                     [var {:type type :associated-method? true :complete? true
                                           :contract config-site}]
                                     :else (do (report! "expected one associated-source parameter as receiver in every declared arity")
                                               nil))))))))
                   (for [[protocol {:keys [methods]}] (sort-by key declarations)
                         [method form] (sort-by (comp pr-str key) methods)]
                     [protocol method form]))]
    {:vars vars :diagnostics @diagnostics}))
