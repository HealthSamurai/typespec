(ns typespec.sarif
  "Encode checker diagnostics in SARIF 2.1.0."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.net URI]))

(def ^:private schema-uri
  "https://docs.oasis-open.org/sarif/sarif/v2.1.0/errata01/os/schemas/sarif-schema-2.1.0.json")

(defn- artifact [root ^URI base ^String file]
  (if (str/starts-with? file "classpath:")
    {:uri (.toASCIIString (URI. "classpath" (subs file (count "classpath:")) nil))}
    (let [path (io/file file)
          full (if (.isAbsolute path) path (io/file root file))
          uri (.toUri (.normalize (.toPath full)))
          relative (.relativize base uri)
          reference (.toASCIIString relative)]
      (if (.isAbsolute relative)
        {:uri reference}
        {:uri (if (re-find #"^[^/]*:" reference) (str "./" reference) reference)
         :uriBaseId "%SRCROOT%"}))))

(defn- region [{:keys [row col end-row end-col]}]
  (when (pos-int? row)
    (let [end-line (when (and (pos-int? end-row) (<= row end-row)) end-row)]
      (cond-> {:startLine row}
        (pos-int? col) (assoc :startColumn col)
        end-line (assoc :endLine end-line)
        (and end-line (pos-int? end-col) (or (> end-line row) (not (pos-int? col)) (<= col end-col)))
        (assoc :endColumn end-col)))))

(defn- location [artifact-for file pos]
  (when (and (string? file) (not (str/blank? file)))
    (let [span (region pos)]
      {:physicalLocation (cond-> {:artifactLocation (artifact-for file)}
                           span (assoc :region span))})))

(defn- result [artifact-for {:keys [code severity file pos message related source-kind reasons missing-cases]}]
  (let [primary (location artifact-for file pos)
        notes (into []
                    (keep-indexed (fn [index {note-file :file at :pos text :message}]
                                    (when-let [site (location artifact-for (if (str/blank? note-file) file note-file) at)]
                                      (cond-> (assoc site :id (inc index))
                                        (seq text) (assoc :message {:text text})))))
                    related)]
    (cond-> {:ruleId code :level (get {:error "error" :warning "warning"} severity "note") :message {:text message}
             :properties (cond-> {:source-kind (name (or source-kind :source))}
                           (seq reasons) (assoc :reasons (vec (sort (map name reasons))))
                           (seq missing-cases) (assoc :missing-cases missing-cases))}
      primary (assoc :locations [primary])
      (seq notes) (assoc :relatedLocations notes))))

(defn report
  ([root status diagnostics] (report root status diagnostics mapv))
  ([root status diagnostics collect]
   (let [base (.toUri (.toPath (.getAbsoluteFile (io/file root))))
         artifact-for (memoize (partial artifact root base))
         rules (into (sorted-set) (map :code) diagnostics)]
     {:version "2.1.0" :$schema schema-uri
      :runs [{:tool {:driver {:name "Typespec" :informationUri "https://github.com/HealthSamurai/typespec"
                             :rules (mapv #(hash-map :id %) rules)}}
              :columnKind "utf16CodeUnits"
              :originalUriBaseIds {"%SRCROOT%" {:uri (.toASCIIString base)}}
              :invocations [{:executionSuccessful (not= 2 status) :exitCode status}]
              :results (collect (partial result artifact-for) diagnostics)}]})))
