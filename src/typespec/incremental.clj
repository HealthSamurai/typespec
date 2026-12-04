(ns typespec.incremental
  "A diagnostics-only cache for body checks and guard validation."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [typespec.baseline :as baseline]
            [typespec.parse :as parse]
            [typespec.types :as t])
  (:import [java.io UncheckedIOException]
           [java.nio.charset StandardCharsets]
           [java.nio.file FileVisitOption Files LinkOption OpenOption Path StandardCopyOption]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent Callable ExecutionException FutureTask]
           [java.util.jar JarFile]))

(defn- file-digest [file]
  (with-open [stream (io/input-stream file)]
    (baseline/stream-fingerprint stream)))

(defn- cache-classloader? []
  (identical? (.getContextClassLoader (Thread/currentThread)) (ClassLoader/getSystemClassLoader)))

(defn- module-to-prefetch [enabled?]
  (when (and enabled? (cache-classloader?) (> (.availableProcessors (Runtime/getRuntime)) 1))
    (let [home (System/getProperty "java.home")
          file (io/file home "lib" "modules")]
      (when (.isFile file) [home file]))))

(defn with-module-fingerprint
  "Runs source preparation while hashing the JDK image and cancels unused work on exit."
  [enabled? prepare]
  (if-let [[home file] (module-to-prefetch enabled?)]
    (let [task (FutureTask. ^Callable (fn [] (file-digest file)))]
      (doto (Thread. task "typespec-jdk-fingerprint")
        (.setDaemon true)
        .start)
      (try
        (prepare {:home home :task task})
        (finally (.cancel task true))))
    (prepare nil)))

(defn- module-fingerprint [home prefetch]
  (if (and prefetch (= home (:home prefetch)))
    (try
      (.get ^FutureTask (:task prefetch))
      (catch ExecutionException e (throw (.getCause e))))
    (let [file (io/file home "lib" "modules")]
      (when (.isFile file) (file-digest file)))))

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

(defn- reduce-syntax [visit initial file]
  (let [literal-loaders (::parse/literal-loader-sites file)]
    (loop [pending (when-let [forms (seq (:forms file))] (list forms))
           result initial]
      (if-let [nodes (first pending)]
        (let [node (first nodes)
              result (visit result node)]
          (if (reduced? result)
            result
            (let [siblings (next nodes)
                  ;; The reader supplies dependencies and bindings for these literal forms.
                  children (when-not (and literal-loaders (= :list (:op node))
                                          (contains? literal-loaders (:pos node)))
                             (seq (:children node)))
                  directives (seq (:directives node))
                  metadata (seq (:meta node))]
              (recur (cond-> (next pending)
                       siblings (conj siblings)
                       children (conj children)
                       directives (conj directives)
                       metadata (conj metadata))
                     result))))
        result))))

(def ^:private global-form-names
  #{"defmacro" "defprotocol" "definterface" "deftype" "defrecord" "reify" "proxy" "defmulti" "defmethod"
    "extend" "extend-type" "extend-protocol" "import-vars" "eval" "load" "load-file" "load-string" "require"
    "resolve" "ns-resolve" "requiring-resolve" "alter-var-root" "with-redefs" "with-redefs-fn"
    "in-ns" "create-ns" "intern" "use" "refer" "alias" "def-impl"})

(defn- global-dependencies? [files opts]
  (or (some #(let [value (get opts %)] (if (coll? value) (seq value) value))
            [:macro-contracts :lint-as :guards :validated-specs :associated-types :externs :extern-resources])
      ;; Automatically loaded sidecars can refer to source Specs without any
      ;; corresponding namespace token in the source files.
      (some #(seq (get-in opts [:extern-contracts %])) [:vars :specs :schema-specs])
      (:schema-provider opts)
      (:clj-kondo-lint-as opts)
      (some #(str/starts-with? (str (:ns %)) "clojure.") files)))

(defn- visible-namespace [visible {:keys [op val children]}]
  (case op
    :opaque (reduced nil)
    :sym (if (and (symbol? val) (global-form-names (name val))) (reduced nil) visible)
    :list (let [[head key] children]
            (if (and (qualified-keyword? (:val key))
                     (symbol? (:val head)) (= "def" (name (:val head))))
              (conj visible (symbol (namespace (:val key))))
              visible))
    visible))

(defn- scan-visibility [snapshots visible previous]
  (loop [remaining (seq snapshots), visible visible, scans (transient {})]
    (if-let [{:keys [file hash source]} (first remaining)]
      (let [saved (get previous file)
            scan (if (and saved (string? hash) (= hash (:hash saved)))
                   saved
                   {:hash hash :namespaces (unreduced (reduce-syntax visible-namespace #{} source))})
            scans (assoc! scans file scan)]
        (if-some [namespaces (:namespaces scan)]
          (recur (next remaining) (if (seq namespaces) (into visible namespaces) visible) scans)
          {:visible nil :scans (persistent! scans)}))
      {:visible visible :scans (persistent! scans)})))

(defn- class-prefix [^String text]
  (when (and text (not (neg? (.indexOf text (int \.)))))
    (when-let [[_ namespace] (re-matches #"(.+)\.[A-Z][^./]*\.?$" text)]
      (symbol (str/replace namespace "_" "-")))))

(defn- add-visible [tokens visible candidate]
  (if (visible candidate) (conj tokens candidate) tokens))

(defn- namespace-tokens [file visible]
  (let [aliases (:aliases file)
        tokens (into #{} (filter visible)
                     (concat [(:ns file)] (vals aliases)
                             (map first (:refer-all file))
                             (map :target (::parse/runtime-requires file))
                             (keep #(some-> (namespace %) symbol) (vals (:refers file)))
                             (map (comp class-prefix str) (vals (:imports file)))))]
    (reduce-syntax (fn [tokens {:keys [op val]}]
                     (if (and (#{:sym :kw} op) (ident? val))
                       (let [qualifier (namespace val)
                             qualified (when qualifier (symbol qualifier))]
                         (cond-> tokens
                           qualified (add-visible visible qualified)
                           qualified (add-visible visible (get aliases qualified))
                           (and (= :sym op) (nil? qualifier)) (add-visible visible val)
                           (= :sym op) (add-visible visible (class-prefix (if qualifier (str val) (name val))))
                           (and (= :sym op) qualifier) (add-visible visible (class-prefix qualifier))))
                       tokens))
                   tokens file)))

(defn- component [start tokens neighbors]
  (loop [pending [start] files #{} seen #{}]
    (if-let [file (peek pending)]
      (let [fresh (remove seen (get tokens file))]
        (recur (into (pop pending) (remove files (mapcat neighbors fresh)))
               (conj files file) (into seen fresh)))
      files)))

(defn- dependency-tokens [snapshots opts scan-cache]
  (let [files (mapv :source snapshots)
        previous (some-> scan-cache deref)
        {:keys [visible scans]}
        (when-not (global-dependencies? files opts)
          (let [initial (into #{} (map :ns) files)]
            (if scan-cache
              (scan-visibility snapshots initial (:scans previous))
              {:visible (reduce #(reduce-syntax visible-namespace %1 %2) initial files)})))
        same-visibility? (and scan-cache (= visible (:visible previous)))
        tokens (when visible
                 (into {}
                       (map (fn [{:keys [file source]}]
                              [file (or (when (and same-visibility?
                                                   (identical? (get scans file) (get-in previous [:scans file])))
                                          (get-in previous [:tokens file]))
                                        (namespace-tokens source visible))]))
                       snapshots))]
    (when scan-cache (reset! scan-cache {:visible visible :scans scans :tokens tokens}))
    tokens))

(defn- dependency-neighbors [tokens]
  (reduce-kv (fn [index file names]
               (reduce #(update %1 %2 (fnil conj []) file) index names))
             {} tokens))

(defn focused-component
  "Returns the file's proper dependency component, or nil when the full project is needed."
  [snapshots opts file scan-cache]
  (when (and file (next snapshots))
    (let [tokens (dependency-tokens snapshots opts scan-cache)]
      (when (contains? tokens file)
        (let [group (component file tokens (dependency-neighbors tokens))]
          (when (< (count group) (count tokens)) group))))))

(defn- dependency-keys
  ([snapshots opts] (dependency-keys snapshots opts nil))
  ([snapshots opts scan-cache]
   (let [hashes (into (sorted-map) (map (juxt :file :hash)) snapshots)]
     (if-let [tokens (dependency-tokens snapshots opts scan-cache)]
       (let [neighbors (dependency-neighbors tokens)]
         (loop [remaining (keys hashes) done {}]
           (if-let [remaining (seq (drop-while #(contains? done %) remaining))]
             (let [group (component (first remaining) tokens neighbors)
                   key (baseline/fingerprint (mapv #(vector % (get hashes %)) (sort group)))]
               (recur (next remaining) (into done (map #(vector % key)) group)))
             done)))
       (zipmap (keys hashes) (repeat (baseline/fingerprint hashes)))))))

(defn- cached-dependency-keys [snapshots entries]
  (reduce (fn [keys {:keys [file]}]
            (let [dependency-key (get-in entries [file :key :dependency-key])]
              (if (string? dependency-key)
                (assoc keys file dependency-key)
                (reduced nil))))
          {} snapshots))

(def ^:private cache-version 5)
(def ^:private checksum-prefix ";; sha256 ")
(def ^:private header-size (+ (count checksum-prefix) 64 1))

(defn- checksum-line [bytes offset size]
  (str checksum-prefix (baseline/fingerprint-bytes bytes offset size) "\n"))

(defn- verified-cache-data [^java.io.File file decoded-cache]
  (let [bytes (Files/readAllBytes (.toPath file))
        size (- (alength bytes) header-size)]
    (when (pos? size)
      (let [header (String. bytes 0 (int header-size) StandardCharsets/US_ASCII)]
        (when (and (str/starts-with? header checksum-prefix)
                   (= header (checksum-line bytes header-size size)))
          (let [previous (some-> decoded-cache deref)]
            (if (= header (:header previous))
              (:data previous)
              (let [data (edn/read-string (String. bytes (int header-size) (int size) StandardCharsets/UTF_8))]
                (when decoded-cache (reset! decoded-cache {:header header :data data}))
                data))))))))

(defn- read-cache [^java.io.File file policy decoded-cache]
  (try
    (when (and (.isFile file) (< (.length file) (* 64 1024 1024)))
      (let [{:keys [version fingerprint source-key entries guard-results] :as cached}
            (verified-cache-data file decoded-cache)]
        (when (and (= cache-version version) (= policy fingerprint) (string? source-key)
                   (map? entries) (map? guard-results))
          cached)))
    (catch Exception _ nil)))

(defn open-cache
  ([root path snapshots opts contracts]
   (open-cache root path snapshots opts contracts nil))
  ([root path snapshots opts contracts module-prefetch]
   (open-cache root path snapshots opts contracts module-prefetch nil))
  ([root path snapshots opts contracts module-prefetch decoded-cache]
   (open-cache root path snapshots opts contracts module-prefetch decoded-cache nil))
  ([root path snapshots opts contracts module-prefetch decoded-cache scan-cache]
   (when (and (string? path) (seq path) (cache-classloader?))
     (try
       (let [requested (io/file path)
             file (.getCanonicalFile (if (.isAbsolute requested) requested (io/file root path)))
             root-path (.toPath (.getCanonicalFile (io/file root)))
             runtime-home (System/getProperty "java.home")
             contract-input (fn [entries]
                              (into (sorted-map)
                                    (map (fn [[name entry]]
                                           [name (assoc (select-keys entry [:source :file :pos :extern/path
                                                                           :extern/bundle :schema-origins :complete?])
                                                        :type (baseline/edn-string (t/stable-binder-ids (:type entry)) true))]))
                                    entries))
             classpath (classpath-inputs)
             policy (baseline/fingerprint [(baseline/checker-version) opts
                                           (System/getProperty "java.runtime.version")
                                           runtime-home (module-fingerprint runtime-home module-prefetch)
                                           classpath
                                           (contract-input (:vars contracts))
                                           (contract-input (:specs contracts))
                                           (contract-input (:schema-specs contracts))
                                           (:diagnostics contracts)])]
         (when (.startsWith (.toPath file) root-path)
           (let [{:keys [entries guard-results] :as cached} (read-cache file policy decoded-cache)
                 ;; Dependency groups can change when any file is added, deleted, or edited.
                 ;; Guard validation can likewise depend on any source contract.
                 source-key (baseline/fingerprint (mapv (juxt :file :hash) snapshots))
                 same-snapshot? (= source-key (:source-key cached))]
             {:file file :policy policy
              :keys (or (when same-snapshot? (cached-dependency-keys snapshots entries))
                        (dependency-keys snapshots (assoc opts :extern-contracts contracts) scan-cache))
              :source-key source-key :previous entries
              :previous-guard-results (when same-snapshot? guard-results)})))
       (catch java.io.IOException _ nil)
       (catch UncheckedIOException _ nil)))))

(defn publish-cache! [{:keys [file policy source-key previous previous-guard-results]}
                      {:keys [entries guard-results]}]
  (when-not (and (= entries previous) (= guard-results previous-guard-results))
    (try
      (io/make-parents file)
      (let [path (.toPath file)
            data {:version cache-version :fingerprint policy :source-key source-key
                  :entries entries :guard-results guard-results}
            text (str (baseline/edn-string data) "\n")
            bytes (.getBytes ^String text StandardCharsets/UTF_8)
            header (.getBytes ^String (checksum-line bytes 0 (alength bytes)) StandardCharsets/US_ASCII)
            temporary (Files/createTempFile (.getParent path) ".typespec-check-" ".edn" (make-array FileAttribute 0))]
        (try
          (with-open [stream (Files/newOutputStream temporary (make-array OpenOption 0))]
            (.write stream header)
            (.write stream bytes))
          (Files/move temporary path (into-array StandardCopyOption [StandardCopyOption/ATOMIC_MOVE
                                                                    StandardCopyOption/REPLACE_EXISTING]))
          (finally (Files/deleteIfExists temporary))))
      (catch java.io.IOException _ nil))))
