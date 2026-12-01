(ns typespec.incremental
  "A diagnostics-only body cache with conservative source components."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [typespec.baseline :as baseline]
            [typespec.types :as t])
  (:import [java.io UncheckedIOException]
           [java.nio.charset StandardCharsets]
           [java.nio.file FileVisitOption Files LinkOption OpenOption Path StandardCopyOption]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util HexFormat]
           [java.util.jar JarFile]))

(defn- file-digest [file]
  (let [digest (MessageDigest/getInstance "SHA-256")
        buffer (byte-array 65536)]
    (with-open [stream (io/input-stream file)]
      (loop []
        (let [n (.read stream buffer)]
          (when (pos? n)
            (.update digest buffer 0 n)
            (recur)))))
    (.formatHex (HexFormat/of) (.digest digest))))

(defn- classpath-inputs []
  (mapv (fn [name]
          (let [file (.getCanonicalFile (io/file name))]
            [(str file)
             (cond
               (.isFile file)
               (do (when (str/ends-with? (str file) ".jar")
                     (with-open [jar (JarFile. file)]
                       (when (some-> (.getManifest jar) .getMainAttributes (.getValue "Class-Path") seq)
                         (throw (java.io.IOException. "classpath extends through a JAR manifest")))))
                   (file-digest file))
               (.isDirectory file)
               (with-open [paths (Files/walk (.toPath file)
                                            (into-array FileVisitOption [FileVisitOption/FOLLOW_LINKS]))]
                 (into []
                       (comp (filter #(and (str/ends-with? (str %) ".class")
                                           (Files/isRegularFile ^Path % (make-array LinkOption 0))))
                             (map (fn [^Path path] [(str path) (file-digest (.toFile path))])))
                       (sort (iterator-seq (.iterator paths)))))
               :else :missing)]))
        (str/split (System/getProperty "java.class.path")
                   (re-pattern (java.util.regex.Pattern/quote java.io.File/pathSeparator)))))

(defn- children [node] (concat (:meta node) (:directives node) (:children node)))

(defn- syntax-nodes [file]
  (mapcat #(tree-seq (comp seq children) children %) (:forms file)))

(def ^:private global-forms
  '#{defmacro defprotocol definterface deftype defrecord reify proxy defmulti defmethod
     extend extend-type extend-protocol import-vars eval load load-file load-string require
     resolve ns-resolve requiring-resolve alter-var-root with-redefs with-redefs-fn
     in-ns create-ns intern use refer alias def-impl})

(defn- grouped-globally? [files opts]
  (or (some #(let [value (get opts %)] (if (coll? value) (seq value) value))
            [:macro-contracts :lint-as :guards :validated-specs :associated-types :externs :extern-resources])
      (:schema-provider opts)
      (:clj-kondo-lint-as opts)
      (some #(str/starts-with? (str (:ns %)) "clojure.") files)
      (some #(some (fn [{:keys [op val]}]
                     (or (= :opaque op)
                         (and (= :sym op) (symbol? val) (global-forms (symbol (name val))))))
                   (syntax-nodes %))
            files)))

(defn- class-prefix [text]
  (when-let [[_ namespace] (re-matches #"(.+)\.[A-Z][^./]*\.?$" (str text))]
    (symbol (str/replace namespace "_" "-"))))

(defn- namespace-tokens [file]
  (let [aliases (:aliases file)
        mentions (mapcat (fn [{:keys [op val]}]
                           (when (and (#{:sym :kw} op) (ident? val))
                             (let [qualified (some-> (namespace val) symbol)]
                               (cond-> (if qualified [qualified (get aliases qualified qualified)] [])
                                 (= :sym op) (conj (when (simple-symbol? val) val)
                                                     (class-prefix val) (class-prefix qualified))))))
                         (syntax-nodes file))]
    (into #{(:ns file)}
          (remove nil?)
          (concat (vals aliases) (map (comp #(when % (symbol %)) namespace) (vals (:refers file)))
                  (map class-prefix (vals (:imports file))) mentions))))

(defn- spec-namespace-tokens [file]
  (keep (fn [{:keys [op children]}]
          (let [[head key] children]
            (when (and (= :list op) (symbol? (:val head)) (= "def" (name (:val head)))
                       (qualified-keyword? (:val key)))
              (symbol (namespace (:val key))))))
        (syntax-nodes file)))

(defn- component [start tokens neighbors]
  (loop [pending [start] files #{} seen #{}]
    (if-let [file (peek pending)]
      (let [fresh (remove seen (get tokens file))]
        (recur (into (pop pending) (remove files (mapcat neighbors fresh)))
               (conj files file) (into seen fresh)))
      files)))

(defn- dependency-keys [snapshots opts]
  (let [hashes (into (sorted-map) (map (juxt :file :hash)) snapshots)
        files (mapv :source snapshots)]
    (if (grouped-globally? files opts)
      (zipmap (keys hashes) (repeat (baseline/fingerprint hashes)))
      (let [visible (into (set (map :ns files)) (mapcat spec-namespace-tokens) files)
            tokens (into {} (map #(vector (:file %) (filterv visible (namespace-tokens %)))) files)
            neighbors (reduce-kv (fn [index file names]
                                   (reduce #(update %1 %2 (fnil conj []) file) index names))
                                 {} tokens)]
        (loop [remaining (keys hashes) done {}]
          (if-let [file (first (drop-while #(contains? done %) remaining))]
            (let [group (component file tokens neighbors)
                  key (baseline/fingerprint (mapv #(vector % (get hashes %)) (sort group)))]
              (recur (next (drop-while #(contains? done %) remaining)) (into done (map #(vector % key)) group)))
            done))))))

(defn- entries-fingerprint [entries]
  ;; EDN preserves the entries, but reads a large sorted map as a hash map.
  (baseline/fingerprint (into (sorted-map) entries)))

(defn- cached-entries [file policy]
  (try
    (when (and (.isFile file) (< (.length file) (* 64 1024 1024)))
      (let [{:keys [version fingerprint entries sha256]} (edn/read-string (slurp file))]
        (when (and (= 1 version) (= policy fingerprint) (map? entries)
                   (= sha256 (entries-fingerprint entries)))
          entries)))
    (catch Exception _ nil)))

(defn open-cache [root path snapshots opts contracts]
  (when (and (string? path) (seq path)
             (identical? (.getContextClassLoader (Thread/currentThread)) (ClassLoader/getSystemClassLoader)))
    (try
      (let [requested (io/file path)
            file (.getCanonicalFile (if (.isAbsolute requested) requested (io/file root path)))
            root-path (.toPath (.getCanonicalFile (io/file root)))
            runtime-home (System/getProperty "java.home")
            modules (io/file runtime-home "lib" "modules")
            contract-input (fn [entries]
                             (into (sorted-map)
                                   (map (fn [[name entry]]
                                          [name (assoc (select-keys entry [:source :file :pos :extern/path
                                                                          :extern/bundle :schema-origins :complete?])
                                                       :type (binding [*print-meta* true]
                                                               (pr-str (t/stable-binder-ids (:type entry)))))]))
                                   entries))
            policy (baseline/fingerprint [(baseline/checker-version) opts
                                          (System/getProperty "java.runtime.version")
                                          runtime-home
                                          (when (.isFile modules) (file-digest modules))
                                          (classpath-inputs)
                                          (contract-input (:vars contracts))
                                          (contract-input (:specs contracts))
                                          (contract-input (:schema-specs contracts))
                                          (:diagnostics contracts)])]
        (when (.startsWith (.toPath file) root-path)
          {:file file :policy policy :keys (dependency-keys snapshots opts)
           :previous (cached-entries file policy)}))
      (catch java.io.IOException _ nil)
      (catch UncheckedIOException _ nil))))

(defn publish-cache! [{:keys [file policy]} entries]
  (try
    (io/make-parents file)
    (let [path (.toPath file)
          temporary (Files/createTempFile (.getParent path) ".typespec-check-" ".edn" (make-array FileAttribute 0))
          data {:version 1 :fingerprint policy :entries entries :sha256 (entries-fingerprint entries)}]
      (try
        (Files/writeString temporary (str (pr-str data) "\n") StandardCharsets/UTF_8 (make-array OpenOption 0))
        (Files/move temporary path (into-array StandardCopyOption [StandardCopyOption/ATOMIC_MOVE
                                                                  StandardCopyOption/REPLACE_EXISTING]))
        (finally (Files/deleteIfExists temporary))))
    (catch java.io.IOException _ nil)))
