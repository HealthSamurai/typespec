(ns typespec.baseline
  "Portable diagnostic and trust snapshots for CI."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.walk :as walk]
            [typespec.check.modules :as modules]
            [typespec.contract-diff :as contracts]
            [typespec.core-types :as core])
  (:import [java.io InputStream]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.util HexFormat]))

(def ^:private version 1)

(defn fingerprint-bytes
  "Hashes a range of bytes with SHA-256."
  [^bytes bytes offset size]
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (.update digest bytes (int offset) (int size))
    (.formatHex (HexFormat/of) (.digest digest))))

(defn edn-string
  "Print complete EDN with fixed print options."
  ([data] (edn-string data false))
  ([data include-meta?]
   (if (and (nil? *print-length*) (nil? *print-level*) (= include-meta? *print-meta*)
            *print-readably* (not *print-dup*) *print-namespace-maps*)
     (pr-str data)
     (binding [*print-length* nil *print-level* nil *print-meta* include-meta?
               *print-readably* true *print-dup* false *print-namespace-maps* true]
       (pr-str data)))))

(defn- fingerprint-text [^String text]
  (let [bytes (.getBytes text StandardCharsets/UTF_8)]
    (fingerprint-bytes bytes 0 (alength bytes))))

(defn fingerprint [data]
  (fingerprint-text (edn-string data)))

(defn- unescaped? [^String s]
  (and (string? s)
       (neg? (.indexOf s (int \")))
       (neg? (.indexOf s (int \\)))
       (neg? (.indexOf s (int \newline)))
       (neg? (.indexOf s (int \return)))
       (neg? (.indexOf s (int \tab)))
       (neg? (.indexOf s (int \formfeed)))
       (neg? (.indexOf s (int \backspace)))))

(defn diagnostic-id
  "First 128 bits of the SHA-256 fingerprint of [code file range message]."
  [{:keys [code file pos message]}]
  ;; Avoid setting up an EDN printer per diagnostic in the common case.
  ;; Keep the generic printer for escaped strings and nonstandard ranges.
  (let [path (str file)
        {:keys [row col end-row end-col]} pos]
    (subs
     (if (and (int? row) (int? col) (int? end-row) (int? end-col)
              (unescaped? code) (unescaped? path) (unescaped? message))
       (fingerprint-text (str "[\"" code "\" \"" path "\" [" row " " col " " end-row " " end-col "] \"" message "\"]"))
       (fingerprint [code path [row col end-row end-col] message]))
     0 32)))

(defn stream-fingerprint
  "Hashes the remaining bytes of an open stream. The caller closes it."
  [^InputStream stream]
  (let [digest (MessageDigest/getInstance "SHA-256")
        buffer (byte-array 65536)]
    (loop []
      (let [size (.read stream buffer)]
        (if (neg? size)
          (.formatHex (HexFormat/of) (.digest digest))
          (do (.update digest buffer 0 size)
              (recur)))))))

(defn- checker-resource-fingerprint [name]
  (when-let [resource (io/resource (str "typespec/" name))]
    (with-open [stream (io/input-stream resource)]
      (stream-fingerprint stream))))

(def ^:private checker-resources
  (let [sources ["associated.clj" "baseline.clj" "builtins.clj" "cancellation.clj" "check.clj"
                 "check/diagnostics.clj" "check/modules.clj" "check/proofs.clj"
                 "check/return_waits.clj" "check/suggestions.clj" "classpath_resources.clj"
                 "comparison.clj" "contract_diff.clj" "contract_exports.clj" "contract_sources.clj"
                 "core_types.clj" "coverage.clj" "dependency_sources.clj" "destructuring.clj"
                 "edits.clj" "effects.clj" "env.clj" "externs.clj" "guards.clj" "incremental.clj"
                 "java.clj" "java_bytecode.clj" "java_generics.clj" "length.clj" "literals.clj"
                 "macro_contracts.clj" "main.clj" "parallel.clj" "parse.clj" "project_contracts.clj"
                 "recursive_types.clj" "refinements.clj" "regex.clj" "schema_provider.clj"
                 "solver.clj" "source_tree.clj" "spec_conform.clj" "stdlib-metadata.edn"
                 "strict_namespaces.clj" "syntax.clj" "type_operators.clj" "types.clj"]]
    (sort (into sources (map #(str % ".clj")) modules/parts))))

(defn- compute-checker-version []
  (fingerprint
   [(mapv checker-resource-fingerprint checker-resources)
    (into (sorted-map) core/externs)]))

(def ^:private checker-fingerprint
  (delay (compute-checker-version)))

(defn checker-version [] @checker-fingerprint)

(defn- start [pos] [(:row pos) (:col pos)])
(defn- end [pos] [(:end-row pos) (:end-col pos)])

(defn- contains-position? [outer pos]
  (and (every? number? (concat (start outer) (end outer) (start pos) (end pos)))
       (not (pos? (compare (start outer) (start pos))))
       (neg? (compare (start pos) (end outer)))
       (not (neg? (compare (end outer) (end pos))))))

(defn- source-sequence [node]
  (concat (:meta node) (:directives node) (:children node)))

(defn- source-extent [node]
  (let [pos (:pos node)
        prefix (->> (concat (:meta node) (:directives node))
                    (keep :pos)
                    (sort-by start)
                    first)]
    (if (and prefix (neg? (compare (start prefix) (start pos))))
      (merge pos (select-keys prefix [:row :col]))
      pos)))

(defn- containing-child [nodes pos]
  (first (keep-indexed (fn [i child] (when (contains-position? (source-extent child) pos) [i child])) nodes)))

(defn- relative-position [outer pos]
  (let [row (:row outer) col (:col outer)]
    [(- (:row pos) row) (- (:col pos) (if (= row (:row pos)) col 1))
     (- (:end-row pos) row) (- (:end-col pos) (if (= row (:end-row pos)) col 1))]))

(defn- node-path [root pos]
  (loop [node root path []]
    (if-let [[i child] (containing-child (source-sequence node) pos)]
      (recur child (conj path i))
      (if (= pos (:pos node))
        path
        (conj path (relative-position (source-extent node) pos))))))

(defn- form-key [form]
  (fingerprint (walk/postwalk #(if (map? %) (dissoc % :pos) %) form)))

(defn- anchor [files form-keys {:keys [file pos]}]
  (let [forms (get files file)]
    (if-let [[i form] (containing-child forms pos)]
      (let [key (form-keys file i)
            ordinal (count (filter #(= key (form-keys file %)) (range i)))]
        [key ordinal (node-path form pos)])
      [:position (start pos) (end pos)])))

(defn snapshot [files relative policy checked]
  (let [forms (into {} (map (fn [{:keys [file forms]}] [(relative file) forms])) files)
        form-keys (memoize (fn [file i] (form-key (get-in forms [file i]))))
        decorate (fn [entry] (assoc entry :anchor (anchor forms form-keys entry)))
        sites (->> (:typespec.check/trust-sites checked)
                   (map #(update % :file relative))
                   (sort-by (juxt :kind :file (comp start :pos) :subject)))]
    {:version version
     :checker @checker-fingerprint
     :runtime [(clojure-version) (System/getProperty "java.specification.version")]
     :policy policy
     :files (vec (sort (keys forms)))
     :diagnostics (into [] (comp (filter #(= :error (:severity %))) (map decorate)) (:diagnostics checked))
     :trust (:trust checked)
     :trust-sites (mapv decorate sites)
     :contracts (contracts/callable-snapshot checked relative)}))

(defn read-snapshot [file]
  (with-open [reader (java.io.PushbackReader. (io/reader file))]
    (let [eof (Object.)
          opts {:eof eof}
          snapshot (edn/read opts reader)]
      (when-not (and (map? snapshot) (identical? eof (edn/read opts reader)))
        (throw (ex-info "expected one baseline EDN map" {})))
      (when-not (= version (:version snapshot))
        (throw (ex-info (str "unsupported baseline version " (pr-str (:version snapshot))) {})))
      (when-not (and (string? (:checker snapshot)) (map? (:policy snapshot)) (vector? (:runtime snapshot))
                     (seq (:files snapshot)) (every? string? (:files snapshot))
                     (vector? (:diagnostics snapshot)) (every? :anchor (:diagnostics snapshot))
                     (map? (:trust snapshot)) (every? nat-int? (vals (:trust snapshot)))
                     (vector? (:trust-sites snapshot)) (every? :anchor (:trust-sites snapshot))
                     (map? (:contracts snapshot)))
        (throw (ex-info "invalid baseline contents" {})))
      snapshot)))

(defn- unmatched [key-fn prior current]
  (let [counts (volatile! (frequencies (map key-fn prior)))]
    (filterv (fn [item]
               (let [key (key-fn item)]
                 (if (pos? (get @counts key 0))
                   (do (vswap! counts update key dec) false)
                   true)))
             current)))

(defn incompatible [message]
  {:version version :status :incompatible :code "TSP840-04" :message message})

(defn compare-snapshots [prior current]
  (let [missing (sort (set/difference (set (:files prior)) (set (:files current))))]
    (cond
      (not= (:checker prior) (:checker current)) (incompatible "Typespec checker version changed")
      (not= (:runtime prior) (:runtime current)) (incompatible "Clojure or JVM version changed")
      (not= (:policy prior) (:policy current)) (incompatible "check paths, configuration or externs changed")
      (seq missing) (incompatible (str "baseline source files are missing: " (pr-str (vec missing))))
      :else
      (let [diagnostic-key (juxt :file :code :severity :message :reasons :type-path :anchor)
            site-key (juxt :kind :file :subject :anchor)
            old-diags (:diagnostics prior)
            new-diags (:diagnostics current)
            added (unmatched diagnostic-key old-diags new-diags)
            resolved (unmatched diagnostic-key new-diags old-diags)
            trust-sites (unmatched site-key (:trust-sites prior) (:trust-sites current))
            growth (into (sorted-map)
                         (for [[kind after] (:trust current)
                               :let [before (get (:trust prior) kind 0)] :when (> after before)]
                           [kind {:before before :after after}]))
            changes (contracts/compare-callable-snapshots (:contracts prior) (:contracts current))]
        {:version version
         :status (if (or (seq added) (seq trust-sites) (seq growth) (seq changes)) :failed :passed)
         :known-errors (- (count new-diags) (count added))
         :new-errors (mapv #(dissoc % :anchor) added)
         :resolved-errors (mapv #(dissoc % :anchor) resolved)
         :new-trust-sites (mapv #(dissoc % :anchor) trust-sites)
         :trust-growth growth
         :contract-changes changes}))))
