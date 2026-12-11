(ns typespec.dependency-sources
  "Read opt-in Clojure dependency declarations without loading namespaces."
  (:require [clojure.string :as str]
            [typespec.baseline :as baseline]
            [typespec.cancellation :as cancellation]
            [typespec.classpath-resources :as resources]
            [typespec.edits :as edits]
            [typespec.externs :as externs]
            [typespec.parse :as parse])
  (:import [java.io InputStream]))

(defn- source-name? [resource]
  (and (resources/relative-name? resource)
       (boolean (re-find #"\.cljc?$" resource))))

(defn- read-snapshot [resource]
  (cancellation/checkpoint!)
  (let [file (str "classpath:" resource)]
    (try
      (let [^bytes bytes (resources/read-local resource "dependency source" #(.readAllBytes ^InputStream %))]
        {:file file :resource resource :bytes bytes :hash (baseline/fingerprint-bytes bytes 0 (alength bytes))})
      (catch Exception error
        {:file file :diagnostic (externs/diagnostic file "TSP9006" (ex-message error))}))))

(defn snapshots [cfg]
  (let [names (:dependency-sources cfg [])]
    (if (and (vector? names) (every? source-name? names) (= (count names) (count (set names))))
      (mapv read-snapshot names)
      [{:diagnostic (externs/diagnostic "typespec.edn" "TSP9004"
                                        ":dependency-sources must be a vector of distinct relative .clj or .cljc resource names")}])))

(defn fingerprints [snapshots]
  (mapv (fn [{:keys [file hash diagnostic]}] [file (or hash diagnostic)]) snapshots))

(defn- resource-namespace? [resource namespace]
  (and namespace
       (= (str/replace resource #"\.cljc?$" "")
          (-> (str namespace) (str/replace "." "/") (str/replace "-" "_")))))

(defn- read-source [{:keys [file resource bytes hash] :as snapshot}]
  (if (:diagnostic snapshot)
    snapshot
    (try
      (let [{:keys [text lossless?]} (edits/source-snapshot bytes hash)
            _ (when-not lossless? (throw (ex-info "dependency source must be valid UTF-8" {})))
            source (parse/parse-string file text)]
        (if (and (resource-namespace? resource (:ns source))
                 (some #(and (= :list (:op %)) (#{'ns 'clojure.core/ns} (-> % :children first :val)))
                       (:forms source)))
          {:source source}
          {:diagnostic (externs/diagnostic file "TSP9005" "dependency namespace must match its classpath resource name")}))
      (catch clojure.lang.ExceptionInfo error
        (cancellation/rethrow-if-canceled! error)
        (let [{:keys [row col msg]} (ex-data error)
              pos (when (and row col) {:row row :col col :end-row row :end-col col})]
          {:diagnostic (externs/diagnostic file "TSP9005" (or msg (ex-message error)) pos)})))))

(defn read-sources [snapshots project-files]
  (let [inputs (mapv (fn [snapshot] (cancellation/checkpoint!) (read-source snapshot)) snapshots)
        project-namespaces (into #{} (map :ns) project-files)
        deps (into [] (comp (keep :source) (remove (comp project-namespaces :ns))) inputs)
        counts (frequencies (map :ns deps))
        duplicates (filter #(< 1 (get counts (:ns %))) deps)]
    {:files (filterv #(= 1 (get counts (:ns %))) deps)
     :diagnostics (into (into [] (keep :diagnostic) inputs)
                        (map (fn [{:keys [file ns]}]
                               (externs/diagnostic file "TSP9004" (str "multiple dependency sources declare " ns))))
                        duplicates)}))
