(ns typespec.strict-namespaces
  "Strict checking scopes from source namespace declarations."
  (:require [typespec.core-types :as core]
            [typespec.env :as env]
            [typespec.parse :as parse]
            [typespec.types :as t]))

(defn- ns-form [file]
  (some #(when (#{'ns 'clojure.core/ns} (env/head file %)) %) (:forms file)))

(defn- declarations [file]
  (let [[_ name & body] (:children (ns-form file))
        body (drop-while #(= :str (:op %)) body)
        metadata (conj (vec (:meta name)) (first body))
        policy (fn [node mode] {:namespace (:ns file) :file (:file file) :pos (:pos node) :mode mode})]
    (mapcat (fn [node]
              (cond
                (= :map (:op node)) (for [[key value] (partition 2 (:children node))
                                         :when (= :typespec/strict (:val key))]
                                     (policy value (parse/node->data value)))
                (= :typespec/strict (:val node)) [(policy node true)]))
            metadata)))

(defn- diagnostic [origin code message]
  (assoc (select-keys origin [:file :pos]) :severity :error :code code :message message))

(defn- libspecs [node prefix]
  (let [[name & args] (if (= :sym (:op node)) [node] (:children node))
        lib (:val name)
        target (when (symbol? lib) (if prefix (symbol (str prefix "." lib)) lib))]
    (when target
      (cond
        (some #(= :as-alias (:val %)) (take-nth 2 args)) []
        (and (seq args) (#{:sym :list :vector} (:op (first args))))
        (mapcat #(libspecs % target) args)
        :else [{:target target :pos (:pos name)}]))))

(defn- required-edges [file]
  (map #(assoc % :file (:file file))
       (concat (for [clause (:children (ns-form file))
                     :when (#{:require :use} (:val (first (:children clause))))
                     node (rest (:children clause))
                     edge (libspecs node nil)]
                 edge)
               (::parse/runtime-requires file))))

(defn- runtime-children [file node]
  (when-not (or (#{:quote :opaque} (:op node))
                (and (= :list (:op node))
                     (#{'ns 'quote 'comment} (or (t/core-name file (:val (first (:children node))))
                                                  (env/head file node)))))
    (:children node)))

(defn- source-nodes [file]
  (let [children (partial runtime-children file)]
    (mapcat #(tree-seq (comp seq children) children %) (:forms file))))

(defn- qualified-edges [file]
  (for [{:keys [op val pos]} (source-nodes file)
        :when (and (= :sym op) (qualified-symbol? val))
        :let [resolved (env/resolve-sym file val)
              target (symbol (namespace resolved))]
        :when (and (not= (:ns file) target) (not (t/resolve-class (:imports file) target)))]
    {:target target :file (:file file) :pos pos}))

(defn- reachable [graph root]
  (loop [pending (conj clojure.lang.PersistentQueue/EMPTY [root [root] nil]) seen (sorted-map)]
    (if-let [[target path origin] (peek pending)]
      (let [pending (pop pending)]
        (if (contains? seen target)
          (recur pending seen)
          (recur (into pending (map (fn [edge] [(:target edge) (conj path (:target edge)) (or origin edge)]))
                       (get graph target))
                 (assoc seen target {:namespace target :path path :origin origin}))))
      (dissoc seen root))))

(defn- build-scopes [files env by-ns]
  (let [valid? #(#{:local :transitive} (:mode %))
        issues (for [[name declarations] (sort-by key by-ns)
                     :let [modes (set (keep #(when (valid? %) (:mode %)) declarations))]
                     declaration declarations
                     :when (or (not (valid? declaration)) (> (count modes) 1))]
                 (diagnostic declaration "TSP730-01"
                             (if (valid? declaration)
                               (str "conflicting :typespec/strict declarations for " name)
                               ":typespec/strict must be :local or :transitive")))
        roots (keep (fn [[_ entries]] (some #(when (= :transitive (:mode %)) %) entries)) by-ns)
        source-ns (set (map :ns files))
        external-ns (into #{} (keep (fn [[sym v]] (when (= :extern (:source v)) (symbol (namespace sym)))))
                          (:vars env))
        graph (when (seq roots)
                (into {} (map (fn [[name files]]
                                [name (vec (distinct (mapcat #(concat (required-edges %) (qualified-edges %))
                                                             (sort-by :file files))))]))
                      (group-by :ns files)))
        closure (into {} (map (fn [{:keys [namespace]}] [namespace (reachable graph namespace)])) roots)
        transitive-ns (into (set (keys closure)) (comp (mapcat keys) (filter source-ns)) (vals closure))
        strict-ns (into transitive-ns (keep (fn [[name entries]] (when (some valid? entries) name))) by-ns)]
    {:strict-ns strict-ns :transitive-ns transitive-ns :issues (vec issues) :closure closure :source-ns source-ns
     :external-ns external-ns
     :files (group-by :ns files)
     :roots (into (sorted-map) (for [[name entries] by-ns]
                                 [name (cond (contains? closure name) :transitive
                                             (some valid? entries) :local
                                             :else :invalid)]))}))

(defn scopes [files env]
  (let [by-ns (group-by :namespace (mapcat declarations (sort-by :file files)))]
    (when (seq by-ns)
      (build-scopes files env by-ns))))

(defn outcomes [{:keys [roots closure source-ns external-ns files]} diagnostics trusted-files]
  (let [by-file (group-by :file diagnostics)
        outcome (memoize (fn [name]
                           (let [issues (mapcat #(get by-file (:file %)) (get files name))]
                             (cond
                               (not (contains? source-ns name)) (if (or (external-ns name) (core/stdlib-publics name))
                                                                 :checked-with-trust :incomplete)
                               (some #(and (= :error (:severity %)) (not= "TSP730-03" (:code %))) issues) :failed
                               (some #(#{"TSP7031" "TSP730-03"} (:code %)) issues) :incomplete
                               (some #(contains? trusted-files (:file %)) (get files name)) :checked-with-trust
                               :else :checked))))
        entries (mapv (fn [[name mode]]
                        (let [dependencies (mapv (fn [[target edge]] (assoc edge :status (outcome target)))
                                                 (get closure name))
                              states (set (cons (outcome name) (map :status dependencies)))]
                          {:namespace name :mode mode
                           :status (or (some states [:failed :incomplete :checked-with-trust]) :checked)
                           :dependencies dependencies}))
                      roots)
        summary (for [{:keys [namespace dependencies]} entries
                      {:keys [status path origin]} dependencies
                      :when (#{:failed :incomplete} status)]
                  (diagnostic origin (if (= :failed status) "TSP730-02" "TSP730-03")
                              (str "strict scope " namespace " depends on " (peek path) " via " (pr-str path)
                                   (if (= :failed status) ", which has errors" ", whose source is incomplete"))))]
    {:scopes (mapv #(update % :dependencies (fn [deps] (mapv (fn [dep] (dissoc dep :origin)) deps))) entries)
     :diagnostics (vec summary)}))
