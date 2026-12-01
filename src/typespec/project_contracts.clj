(ns typespec.project-contracts
  "Assemble public contract declarations, referenced specs, and source uses after a full check."
  (:require [typespec.spec-conform :as conform]
            [typespec.types :as t]))

(defn dependency-paths
  "Shortest paths from a signature to each referenced spec."
  [specs ty]
  (loop [pending (into clojure.lang.PersistentQueue/EMPTY (map vector (sort (t/type-references ty))))
         paths (sorted-map)]
    (if-let [path (peek pending)]
      (let [k (peek path)
            pending (pop pending)]
        (if (contains? paths k)
          (recur pending paths)
          (recur (into pending (map #(conj path %) (sort (t/type-references (get-in specs [k :type])))))
                 (assoc paths k path))))
      paths)))

(defn- location [relative {:keys [file pos]}]
  (when file {:file (relative file) :pos pos}))

(defn- multimethod-data [env sym relative]
  (when-let [definitions (seq (get-in env [:multimethod-declarations sym]))]
    (let [position (juxt :file (comp :row :pos) (comp :col :pos))]
      (cond-> {:definitions (mapv #(location relative %) (sort-by position definitions))
               :registrations (mapv (fn [entry]
                                      (cond-> (location relative entry)
                                        (contains? entry :dispatch) (assoc :dispatch (pr-str (:dispatch entry)))))
                                    (sort-by position (get-in env [:multimethod-registrations sym])))}
        (get-in env [:multimethod-dispatches sym])
        (assoc :projection (get-in env [:multimethod-dispatches sym]))))))

(defn index [{:keys [env sigs uses]} relative]
  (let [by-var (group-by :var uses)
        specs (:specs env)]
    (binding [t/*cur-ns* nil]
      (vec
       (for [[sym {:keys [private? protocol source contract contract-declarations contract-comparison contract-gaps] :as entry}] (sort-by key (:vars env))
             :when (not private?)
             :let [signature (get sigs sym (:type entry))
                   multimethod (multimethod-data env sym relative)]]
         (cond-> {:var (str sym)
                  :source source
                  :signature (t/show signature)
                  :declaration (or (location relative contract) (location relative entry))
                  :specs (mapv (fn [key]
                                 (let [spec (get specs key)
                                       output (conform/tagged-result env nil key)]
                                   (cond-> {:name (str key) :type (some-> spec :type t/show)
                                            :declaration (location relative spec)}
                                     output (assoc :conform (t/show output)))))
                               (keys (dependency-paths specs signature)))
                  :uses (mapv #(assoc (location relative %) :kind (:kind %)) (get by-var sym))}
           protocol (assoc :protocol (str protocol))
           (:extern/path entry) (assoc :extern
                                       (cond-> {:path (:extern/path entry) :trusted (not (:parts entry))}
                                         (:extern/bundle entry) (merge (update (:extern/bundle entry) :namespace str))
                                         (:extern/origin entry) (assoc :origin (:extern/origin entry))))
           multimethod (assoc :multimethod multimethod)
           (seq contract-declarations) (assoc :declarations (mapv #(assoc (location relative %) :source (:source %)) contract-declarations))
           (seq contract-gaps) (assoc :gaps (mapv #(assoc (location relative %) :reason (:reason %)) contract-gaps))
           contract-comparison (assoc :comparison contract-comparison)))))))
