(ns typespec.incremental
  "A diagnostics-only cache for body checks and guard validation."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [typespec.baseline :as baseline]
            [typespec.cancellation :as cancellation]
            [typespec.parse :as parse]
            [typespec.types :as t])
  (:import [java.io BufferedReader BufferedWriter ByteArrayInputStream DataOutputStream InputStreamReader OutputStream OutputStreamWriter
            PushbackReader UncheckedIOException]
           [java.nio.channels Channels WritableByteChannel]
           [java.nio.charset StandardCharsets]
           [java.nio.file FileVisitOption Files LinkOption OpenOption Path StandardCopyOption]
           [java.nio.file.attribute FileAttribute]
           [java.security DigestOutputStream MessageDigest]
           [java.util HexFormat]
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

(defn- with-prefetch [thread-name ^Callable compute prepare]
  (let [task (FutureTask. compute)]
    (doto (Thread. task ^String thread-name)
      (.setDaemon true)
      .start)
    (try
      (prepare task)
      (finally (.cancel task true)))))

(defn- prefetched [^FutureTask task]
  (try
    (.get task)
    (catch ExecutionException e (throw (.getCause e)))))

(defn with-module-fingerprint
  "Runs source preparation while hashing the JDK image and cancels unused work on exit."
  [enabled? prepare]
  (if-let [[home file] (module-to-prefetch enabled?)]
    (with-prefetch "typespec-jdk-fingerprint" #(file-digest file)
      #(prepare {:home home :task %}))
    (prepare nil)))

(defn- module-fingerprint [home prefetch]
  (if (and prefetch (= home (:home prefetch)))
    (prefetched (:task prefetch))
    (let [file (io/file home "lib" "modules")]
      (when (.isFile file) (file-digest file)))))

(defn- classpath-inputs []
  (mapv (fn [name]
          (cancellation/checkpoint!)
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

(defn with-session-classpath
  "Read the live classpath during editor source discovery. Never share it across requests."
  [prepare]
  (if (and (cache-classloader?) (> (.availableProcessors (Runtime/getRuntime)) 1))
    (with-prefetch "typespec-editor-classpath" (bound-fn [] (classpath-inputs)) prepare)
    (prepare nil)))

(defn- editor-source-digest [inputs]
  ;; Frame each path and hash separately in source order. writeUTF prefixes
  ;; each field with its byte length. Oversized fields disable session reuse
  ;; through the same IOException fallback as unreadable classpath entries.
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (with-open [out (DataOutputStream. (DigestOutputStream. (OutputStream/nullOutputStream) digest))]
      (doseq [{:keys [file sha256]} inputs]
        (.writeUTF out file)
        (.writeUTF out sha256)))
    (.formatHex (HexFormat/of) (.digest digest))))

(defn diagnostic-session-key
  "Identify a diagnostics pull within a single running server. The loaded
  checker and JDK stay fixed, but class files and JARs can change on disk."
  ([root inputs opts contracts]
   (diagnostic-session-key root inputs opts contracts nil))
  ([root inputs opts contracts prefetch]
   (when (and (cache-classloader?) (every? :sha256 inputs))
     (try
       (baseline/fingerprint [(str root) (editor-source-digest inputs)
                              (baseline/edn-string opts true)
                              (baseline/edn-string contracts true)
                              (if prefetch (prefetched prefetch) (classpath-inputs))])
       (catch java.io.IOException _ nil)
       (catch UncheckedIOException _ nil)))))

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
            [:macro-contracts :lint-as :guards :validated-specs :associated-types :externs :extern-resources :dependency-sources])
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

(def ^:private cache-version 7)
(def ^:private checksum-prefix (str ";; sha256 v" cache-version " "))
(def ^:private header-size (+ (count checksum-prefix) 64 1))
(def ^:private cache-size-limit (* 64 1024 1024))

(defn- checksum-line [hash]
  (str checksum-prefix hash "\n"))

(defn- decode-cache-section [^bytes bytes offset length]
  (try
    ;; Decode only this section. A String for the whole body or report can
    ;; otherwise keep a second, wide copy alive until all EDN was read.
    (let [stream (ByteArrayInputStream. bytes (int offset) (int length))]
      (with-open [reader (PushbackReader. (BufferedReader. (InputStreamReader. stream StandardCharsets/UTF_8)))]
        (edn/read reader)))
    (catch Exception _ nil)))

(defn- manifest-end [^bytes bytes]
  (loop [offset (long header-size)]
    (when (< offset (alength bytes))
      (if (= 10 (aget bytes offset)) offset (recur (unchecked-inc offset))))))

(defn- cache-sections [^bytes bytes]
  (when-let [end (manifest-end bytes)]
    (let [{:keys [version fingerprint source-key body-size report] :as manifest}
          (decode-cache-section bytes header-size (- end header-size))
          start (inc end)
          size (- (alength bytes) start)]
      (when (and (= cache-version version) (string? fingerprint) (string? source-key)
                 (pos-int? body-size) (<= body-size size)
                 (if report (and (map? report) (< body-size size)) (= body-size size)))
        (cond-> (assoc manifest ::body (delay (decode-cache-section bytes start body-size)))
          report (assoc ::report-result (delay (decode-cache-section bytes (+ start body-size) (- size body-size)))))))))

(defn- verified-cache-data [^java.io.File file decoded-cache]
  (let [bytes (Files/readAllBytes (.toPath file))
        size (- (alength bytes) header-size)]
    (when (pos? size)
      (let [header (String. bytes 0 (int header-size) StandardCharsets/US_ASCII)]
        (when (and (str/starts-with? header checksum-prefix)
                   (= header (checksum-line (baseline/fingerprint-bytes bytes header-size size))))
          (let [previous (some-> decoded-cache deref)]
            (if (= header (:header previous))
              (:data previous)
              (let [data (cache-sections bytes)]
                (when decoded-cache (reset! decoded-cache {:header header :data data}))
                data))))))))

(defn- read-cache [^java.io.File file decoded-cache]
  (try
    (when (and (.isFile file) (< (.length file) cache-size-limit))
      (verified-cache-data file decoded-cache))
    (catch Exception _ nil)))

(defn read-candidate
  "Reads the local cache envelope without trusting its source or policy keys yet."
  [root path decoded-cache]
  (when (and (string? path) (seq path) (cache-classloader?))
    (try
      (let [requested (io/file path)
            file (.getCanonicalFile (if (.isAbsolute requested) requested (io/file root path)))
            root-path (.toPath (.getCanonicalFile (io/file root)))]
        (when (.startsWith (.toPath file) root-path)
          {:file file :stored (read-cache file decoded-cache)}))
      (catch java.io.IOException _ nil))))

(defn- cache-policy [opts contracts module-prefetch]
  (try
    (let [runtime-home (System/getProperty "java.home")
          contract-input (fn [entries]
                           (into (sorted-map)
                                 (map (fn [[name entry]]
                                        [name (assoc (select-keys entry [:source :file :pos :extern/path
                                                                        :extern/bundle :schema-origins :complete?])
                                                     :type (baseline/edn-string (t/stable-binder-ids (:type entry)) true))]))
                                 entries))
          classpath (classpath-inputs)]
      (baseline/fingerprint [(baseline/checker-version) opts
                             (System/getProperty "java.runtime.version")
                             runtime-home (module-fingerprint runtime-home module-prefetch)
                             classpath
                             (contract-input (:vars contracts))
                             (contract-input (:specs contracts))
                             (contract-input (:schema-specs contracts))
                             (:diagnostics contracts)]))
    (catch java.io.IOException _ nil)
    (catch UncheckedIOException _ nil)))

(defn- snapshots-key [snapshots]
  (baseline/fingerprint (mapv (juxt :file :hash) snapshots)))

(defn report-inputs
  "Selects the namespace index of a saved CLI report matching the source paths and output mode."
  [{:keys [stored]} root sources capture-shas?]
  (let [{:keys [files] :as report} (:report stored)]
    (when (and (= (str root) (:root report)) (= capture-shas? (:capture-shas? report))
               (vector? files) (= sources (mapv :file files)))
      files)))

(defn same-snapshot? [{:keys [stored]} snapshots]
  (= (snapshots-key snapshots) (:source-key stored)))

(defn cached-report [{:keys [stored]} opts contracts module-prefetch]
  (when (= (:fingerprint stored) (cache-policy opts contracts module-prefetch))
    (let [result (force (::report-result stored))]
      (when (and (= (count (get-in stored [:report :files])) (:files result))
                 (vector? (:diagnostics result)) (map? (:trust result)))
        result))))

(defn- cached-body [stored]
  (let [{:keys [entries guard-results] :as body} (force (::body stored))]
    (when (and (map? entries) (map? guard-results)) body)))

(defn open-candidate [{:keys [file stored]} snapshots opts contracts module-prefetch scan-cache]
  (when-let [policy (when file (cache-policy opts contracts module-prefetch))]
    (let [cached (when (= policy (:fingerprint stored)) stored)
          {:keys [entries guard-results]} (when cached (cached-body cached))
          ;; Dependency groups can change when any file is added, deleted, or edited.
          ;; Guard validation can likewise depend on any source contract.
          source-key (snapshots-key snapshots)
          same-snapshot? (= source-key (:source-key cached))]
      {:file file :policy policy
       :keys (or (when same-snapshot? (cached-dependency-keys snapshots entries))
                 (dependency-keys snapshots (assoc opts :extern-contracts contracts) scan-cache))
       :source-key source-key :previous entries
       :previous-guard-results (when same-snapshot? guard-results)
       :previous-report (when same-snapshot? (:report cached))
       :previous-report-result (when same-snapshot? (::report-result cached))})))

(defn open-cache
  ([root path snapshots opts contracts]
   (open-cache root path snapshots opts contracts nil))
  ([root path snapshots opts contracts module-prefetch]
   (open-cache root path snapshots opts contracts module-prefetch nil))
  ([root path snapshots opts contracts module-prefetch decoded-cache]
   (open-cache root path snapshots opts contracts module-prefetch decoded-cache nil))
  ([root path snapshots opts contracts module-prefetch decoded-cache scan-cache]
   (open-candidate (read-candidate root path decoded-cache) snapshots opts contracts module-prefetch scan-cache)))

(defn- cache-section [data limit]
  ;; Avoid retaining a full printed String and its growing buffer alongside
  ;; the encoded bytes. Enforce the byte limit while printing each section.
  (let [chunks (volatile! [])
        size (volatile! 0)
        sink (reify WritableByteChannel
               (isOpen [_] true)
               (close [_])
               (write [_ buffer]
                 (let [n (.remaining ^java.nio.ByteBuffer buffer)]
                   (when (>= (vswap! size + n) limit)
                     (throw (ex-info "cache section too large" {::oversize true})))
                   (cancellation/checkpoint!)
                   (let [chunk (byte-array n)]
                     (.get ^java.nio.ByteBuffer buffer chunk)
                     (vswap! chunks conj chunk))
                   n)))]
    (try
      (with-open [writer (BufferedWriter. (OutputStreamWriter. (Channels/newOutputStream sink)
                                                             StandardCharsets/UTF_8))]
        (binding [*out* writer *print-length* nil *print-level* nil *print-meta* false
                  *print-readably* true *print-dup* false *print-namespace-maps* true]
          (pr data)
          (.write writer "\n")))
      {:chunks @chunks :size @size}
      (catch clojure.lang.ExceptionInfo e
        (when-not (::oversize (ex-data e)) (throw e))))))

(defn- cache-payload [manifest entries guard-results report]
  (let [budget (- cache-size-limit header-size)]
    (when-let [body (cache-section {:entries entries :guard-results guard-results} budget)]
      (let [manifest (assoc manifest :body-size (:size body))
            left (- budget (:size body))]
        (or (when report
              (when-let [header (cache-section (assoc manifest :report (dissoc report :result)) left)]
                (when-let [result (cache-section (:result report) (- left (:size header)))]
                  (concat (:chunks header) (:chunks body) (:chunks result)))))
            (when-let [header (cache-section manifest left)]
              (concat (:chunks header) (:chunks body))))))))

(defn- payload-checksum [sections]
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (doseq [^bytes section sections] (.update digest section))
    (.formatHex (HexFormat/of) (.digest digest))))

(defn publish-cache! [{:keys [file policy source-key previous previous-guard-results
                             previous-report previous-report-result]}
                      {:keys [entries guard-results report]}]
  (when-not (and (= entries previous) (= guard-results previous-guard-results)
                 (or (nil? report)
                     (and (= (dissoc report :result) previous-report)
                          (= (:result report) (force previous-report-result)))))
    (let [manifest {:version cache-version :fingerprint policy :source-key source-key}]
      (when-let [sections (cache-payload manifest entries guard-results report)]
        (try
          (io/make-parents file)
          (let [path (.toPath file)
                header (.getBytes ^String (checksum-line (payload-checksum sections)) StandardCharsets/US_ASCII)
                temporary (Files/createTempFile (.getParent path) ".typespec-check-" ".edn" (make-array FileAttribute 0))]
            (try
              (with-open [stream (Files/newOutputStream temporary (make-array OpenOption 0))]
                (.write stream header)
                (doseq [^bytes section sections] (.write stream section)))
              (Files/move temporary path (into-array StandardCopyOption [StandardCopyOption/ATOMIC_MOVE
                                                                        StandardCopyOption/REPLACE_EXISTING]))
              (finally (Files/deleteIfExists temporary))))
          (catch java.io.IOException _ nil))))))
