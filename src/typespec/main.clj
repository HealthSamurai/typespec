(ns typespec.main
  "Command line and editor integration."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [typespec.baseline :as baseline]
            [typespec.cancellation :as cancellation]
            [typespec.dependency-sources :as dependency-sources]
            [typespec.edits :as edits]
            [typespec.effects :as effects]
            [typespec.parse :as parse]
            [typespec.parallel :as parallel]
            [typespec.timings :as timings]
            [typespec.sarif :as sarif]
            [typespec.signature-help :as signature-help]
            [typespec.key-completion :as key-completion]
            [typespec.types :as t]
            [typespec.check :as check]
            [typespec.env :as env]
            [typespec.externs :as externs]
            [typespec.incremental :as incremental]
            [typespec.lsp :as lsp]
            [typespec.macro-contracts :as macro-contracts]
            [typespec.contract-diff :as contract-diff]
            [typespec.contract-exports :as contract-exports]
            [typespec.schema-provider :as schema]
            [typespec.project-contracts :as project-contracts]
            [typespec.source-tree :as source-tree]
            [typespec.watch :as watch])
  (:import [java.io BufferedWriter IOException InputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file LinkOption NoSuchFileException Path]
           [java.util Locale])
  (:gen-class))

(def ^:private follow-source-links (make-array LinkOption 0))

(defn- source-path-key ^Path [^Path path]
  (try
    (.toRealPath path follow-source-links)
    (catch IOException _
      ;; A missing entry can still have a readable parent, for example a
      ;; dangling link seen through two source roots.
      (if-let [parent (.getParent (.toAbsolutePath path))]
        (try
          (.resolve (.toRealPath parent follow-source-links) (.getFileName path))
          (catch IOException _ path))
        path))))

(defn- record-source-path [entries key path value]
  (let [[previous] (get entries key)]
    (if (or (nil? previous) (= path key)
            (and (not= previous key)
                 (let [candidate (str path)
                       existing (str previous)]
                   (neg? (compare [(count candidate) candidate] [(count existing) existing])))))
      (assoc entries key [path value])
      entries)))

(defn- walk-sources [root add-source sources on-failure]
  (source-tree/reduce-paths (.toPath (io/file root))
                            (fn [files ^Path path directory?]
                              (if (and (not directory?) (re-find #"\.cljc?$" (str (.getFileName path))))
                                (add-source files path)
                                files))
                            sources on-failure))

(defn source-files
  ([paths] (source-files paths nil))
  ([paths on-failure]
   (if (next paths)
     (let [failures (when on-failure (volatile! {}))
           add-source (fn [files path] (record-source-path files (source-path-key path) path nil))
           failed (when failures
                    (fn [path error]
                      (vswap! failures record-source-path (source-path-key path) path error)))
           sources (reduce #(walk-sources %2 add-source %1 failed) {} paths)]
       (when failures
         (doseq [[path error] (vals @failures)] (on-failure path error)))
       (sort (map (comp str first) (vals sources))))
     (if-let [root (first paths)]
       (sort (walk-sources root #(conj %1 (str %2)) #{} on-failure))
       ()))))

(defn- local-file [root name]
  (let [path (io/file name)] (if (.isAbsolute path) path (io/file root name))))

(defn- config-snapshot
  ([root] (config-snapshot root nil))
  ([root path]
   (let [file (local-file root (or path "typespec.edn"))]
     (if (or path (.exists file))
       (try
         (let [{:keys [text sha256]} (edits/read-source file)
               eof (Object.)
               reader (java.io.PushbackReader. (java.io.StringReader. text))
               opts {:eof eof}
               form (edn/read opts reader)
               data (if (and (nil? path) (identical? eof form)) {} form)]
           (when-not (map? data)
             (throw (ex-info "expected an EDN map" {})))
           (when-not (identical? eof (edn/read opts reader))
             (throw (ex-info "expected a single EDN map" {})))
           {:data data :sha256 sha256 :file (str file)})
         (catch Exception e
           (throw (ex-info (str "cannot read config " file " (" (ex-message e) ")") {::usage-error true} e))))
       {:data {} :file (str file)}))))

(defn load-config [root] (:data (config-snapshot root)))

(defn- configured-options [root opts]
  (merge (:data (config-snapshot root (:config-file opts))) (dissoc opts :config-file)))

(defn- baseline-policy [root paths cfg externs]
  (let [entries (fn [entries]
                  (into (sorted-map)
                        (map (fn [[k v]]
                               [k (update (select-keys v [:type :extern/path :extern/resource :extern/bundle])
                                          :type t/stable-binder-ids)]))
                        entries))
        deps (io/file root "deps.edn")]
    (cond-> {:paths (vec (sort (distinct paths)))
             :config (dissoc cfg :paths :baseline :audit-ignores :track-uses :incremental ::config-file
                             ::check/diagnostics-only ::check/capture-refinements ::check/capture-definitions
                             ::check/capture-callables ::capture-sources ::source-overrides ::edit-context
                             ::require-utf8 ::dependency-fingerprints)
             :deps (when (.isFile deps) (baseline/fingerprint (slurp deps)))
             :externs (baseline/fingerprint (cond-> [(entries (:vars externs)) (entries (:specs externs))]
                                              (seq (:schema-specs externs)) (conj (entries (:schema-specs externs)))))}
      (seq (::dependency-fingerprints cfg)) (assoc :dependency-sources (::dependency-fingerprints cfg)))))

(def ^:private invalid-source-encoding-message "source file is not valid UTF-8")

(defn- parse-coverage-file [file]
  (try
    (let [{:keys [text lossless?]} (edits/source-snapshot (edits/read-source-bytes file) nil)]
      (if lossless?
        (let [hash (baseline/fingerprint text)]
          (try
            {:file file :hash hash :source (parse/parse-string file text)}
            (catch Exception e
              (cancellation/rethrow-if-canceled! e)
              (let [{:keys [row col]} (ex-data e)]
                {:file file :hash hash
                 :gap (cond-> {:file file :reason :parse-error :message (.getMessage e)}
                        (and row col) (assoc :pos {:row row :col col :end-row row :end-col col}))}))))
        {:file file :gap {:file file :reason :invalid-source-encoding :message invalid-source-encoding-message}}))
    (catch Exception e
      (cancellation/rethrow-if-canceled! e)
      {:file file :gap {:file file :reason :unreadable-file :message (.getMessage e)}})))

(defn- relative-diagnostic [relative diagnostic]
  (cond-> (update diagnostic :file relative)
    (:unknown-origin diagnostic) (update-in [:unknown-origin :file] relative)
    (:related diagnostic) (update :related (partial mapv #(update % :file relative)))))

(defn- relative-coverage [relative report]
  (-> report
      (update :gaps #(mapv (fn [gap] (update gap :file relative)) %))
      (cond-> (:hints report) (update :hints #(mapv (fn [hint] (update hint :file relative)) %)))
      (update :project-diagnostics (partial mapv (partial relative-diagnostic relative)))
      (update :expressions
              #(mapv (fn [site]
                       (let [file (relative (:file site))
                             {:keys [row col end-row end-col]} (:pos site)]
                         (-> site
                             (assoc :file file :id (str file ":" row ":" col "-" end-row ":" end-col))
                             (update :diagnostics (partial mapv (partial relative-diagnostic relative)))))) %))))

(defn- project-relative [root]
  (let [prefix (str (.getPath (io/file root)) "/")]
    #(if (str/starts-with? (str %) prefix) (subs (str %) (count prefix)) (str %))))

(defn- load-project-contracts [root cfg files]
  (let [contracts (externs/load-contracts root cfg files)]
    (if (contains? cfg :schema-provider)
      (try (assoc contracts :schema-specs (-> (schema/compile-project root (:schema-provider cfg))
                                             schema/verify-artifact! schema/declaration-contracts))
           (catch clojure.lang.ExceptionInfo e (update contracts :diagnostics conj (schema/error-diagnostic e))))
      contracts)))

(defn- source-roots [root paths cfg]
  (mapv #(local-file root %) (or (seq paths) (:paths cfg) ["src"])))

(defn- file-digests [files]
  (into (sorted-map)
        (map (fn [file] [(str file) (when (.isFile (io/file file)) (:sha256 (edits/read-source file)))]))
        files))

(defn- edit-context [root paths cfg contracts]
  (let [contract-files (for [entry (concat (vals (:specs contracts)) (vals (:vars contracts)))
                             :let [file (:extern/path entry)]
                             :when (and (string? file) (not (str/starts-with? file "classpath:")))]
                         file)
        policy-files (cond-> ["deps.edn"]
                       (:clj-kondo-lint-as cfg) (conj ".clj-kondo/config.edn"))
        files (map #(local-file root %) (distinct (concat policy-files contract-files)))]
    {:policy (baseline-policy root paths cfg contracts)
     :files (file-digests (cons (or (::config-file cfg) (io/file root "typespec.edn")) files))}))

(defn run-schema
  "Generate or verify the configured offline schema artifact."
  [root paths action]
  (try
    (let [cfg (load-config root)
          artifact (schema/compile-project root (:schema-provider cfg))
          generated (schema/declaration-contracts artifact)
          files (mapv parse/parse-file (source-files (source-roots root paths cfg)))
          contracts (assoc (externs/load-contracts root cfg files) :schema-specs generated)
          [_ environment-issues] (env/build files contracts)
          issues (into [] (comp (filter #(= "TSP150-03" (:code %)))
                                 (map (partial relative-diagnostic (project-relative root)))) environment-issues)]
      (when (empty? issues)
        (case action
          :generate (schema/publish-artifact! artifact)
          :verify (schema/verify-artifact! artifact)))
      {:artifact (:path artifact) :declarations (count generated)
       :losses (vec (distinct (mapcat :schema-losses (vals generated)))) :diagnostics issues})
    (catch clojure.lang.ExceptionInfo e
      (cancellation/rethrow-if-canceled! e)
      {:diagnostics [(schema/error-diagnostic e)]})))

(defn- read-kondo-lint-as [root]
  (let [path ".clj-kondo/config.edn"]
    (try
      (let [config (edn/read-string (slurp (io/file root path)))]
        (if (map? config)
          {::check/imported-lint-as (:lint-as config)}
          (throw (ex-info "expected a configuration map" {}))))
      (catch Exception _
        {::check/lint-as-diagnostics
         [(macro-contracts/lint-as-diagnostic path :warning "cannot read clj-kondo lint-as configuration" :unreadable-lint-as)]}))))

(defn- source-input-diagnostic [file code reason message {:keys [row col]}]
  (let [row (or row 1) col (or col 1)]
    {:file file :diagnostic {:file file :code code :severity :error :message message :reasons #{reason}
                             :pos {:row row :col col :end-row row :end-col col}}}))

(defn- reader-input-failure [file exception]
  (let [{:keys [msg] :as data} (ex-data exception)]
    (when (::parse/reader-error data)
      (source-input-diagnostic file "TSP9005" :parse-error (or msg (ex-message exception)) data))))

(defn- parse-partial-input [file text]
  (try
    {:file file :source (parse/parse-string file text)}
    (catch clojure.lang.ExceptionInfo e
      (if-let [issue (reader-input-failure file e)]
        (if-let [prefix (parse/recover-prefix file text (ex-data e))]
          (assoc issue :source prefix)
          issue)
        (throw e)))))

(defn- editor-snapshot [file previous]
  ;; Editor responses use the parsed tree and the hash for fixes. A changed
  ;; file must be decoded from the exact bytes we just hashed.
  (let [bytes (edits/read-source-bytes file)
        sha (baseline/fingerprint-bytes bytes 0 (alength bytes))]
    (if (= sha (:hash previous))
      {:sha256 sha}
      (edits/source-snapshot bytes sha))))

(defn- read-check-input [file override previous
                         {:keys [hash? capture-sources? recover? partial-files require-utf8? editor-hashes?]}]
  (cancellation/checkpoint!)
  (try
    (let [partial? (contains? partial-files file)]
      (if (or hash? capture-sources? partial? require-utf8?)
        (let [started (timings/start)
              snapshot (if-let [bytes (:bytes override)]
                         (edits/source-snapshot bytes (:hash override))
                         (or override
                             (cond
                               (and editor-hashes? previous) (editor-snapshot file previous)
                               (or hash? capture-sources? partial?) (edits/read-source file)
                               :else (edits/source-snapshot (edits/read-source-bytes file) nil))))
              {:keys [text sha256 lossless?]} snapshot
              _ (timings/elapsed! :read-decode started)]
          (if (and require-utf8? (false? lossless?))
            (let [message invalid-source-encoding-message]
              (if recover?
                (source-input-diagnostic file "TSP9006" :invalid-source-encoding message nil)
                (throw (ex-info (str message " (" file ")") {:file file}))))
            (let [hash (when hash? (or sha256 (edits/text-sha text)))
                  parsed (cond
                           (and previous (= hash (:hash previous))) {:file file :source (:source previous)}
                           partial? (timings/timed :parse (parse-partial-input file text))
                           :else {:file file :source (timings/timed :parse (parse/parse-string file text))})]
              (cond-> parsed
                hash? (assoc :hash hash)
                capture-sources? (assoc :sha256 sha256)
                (and capture-sources? (not editor-hashes?)) (assoc :text text :lossless? lossless?)))))
        {:file file :source (parse/parse-file file)}))
    (catch clojure.lang.ExceptionInfo e
      (or (and recover? (reader-input-failure file e)) (throw e)))
    (catch java.io.IOException e
      (if recover?
        (let [message (cond
                        (instance? java.nio.file.NoSuchFileException e) "source file no longer exists"
                        (instance? java.nio.file.AccessDeniedException e) "permission denied reading source file"
                        :else (str "cannot read source file" (when-let [detail (ex-message e)] (str " (" detail ")"))))]
          (source-input-diagnostic file "TSP9006" :unreadable-file message nil))
        (throw e)))))

(defn- read-check-inputs [sources overrides previous opts]
  (let [read-all (fn [] (parallel/ordered-mapv #(read-check-input % (get overrides %) (get previous %) opts)
                                              sources))]
    (if (>= (count sources) 32) (parse/with-batch-symbols read-all) (read-all))))

(defn- source-coverage [relative sources read-files scan-gaps reader-diagnostics dependency-diagnostics]
  (let [gaps (into (into (vec (distinct (sort-by (juxt :file :reason) scan-gaps)))
                        (map (fn [{:keys [file reasons pos]}]
                               {:file file :reason (first reasons) :pos pos}))
                        reader-diagnostics)
                   (map (fn [{:keys [file pos]}]
                          {:file file :reason :dependency-source-error :pos pos}))
                   dependency-diagnostics)]
    {:status (cond (seq gaps) :partial (empty? sources) :empty :else :complete)
     :found (count sources)
     :read (count read-files)
     :files (mapv relative read-files)
     :gaps (mapv #(update % :file relative) gaps)}))

(defn- find-source-path [sources path]
  (or (some #{path} sources)
      (let [file (io/file path)
            canonical (.getCanonicalPath file)]
        (or (some #{canonical} sources)
            (when (.exists file)
              (some #(when (= canonical (.getCanonicalPath (io/file %))) %) sources))))))

(defn- resolve-source-buffers [root sources buffers]
  (reduce-kv (fn [overrides name snapshot]
               (let [path (local-file root name)
                     source (or (find-source-path sources (str path)) (str (.normalize (.toPath path))))]
                 (when (contains? overrides source)
                   (throw (ex-info (str "multiple buffers for source file " name) {})))
                 (assoc overrides source snapshot)))
             {} buffers))

(def ^:private check-cache-path ".typespec/check-cache.edn")

(defn- read-source-snapshots [sources]
  (try
    (parallel/ordered-mapv
     (fn [file]
       (cancellation/checkpoint!)
       (let [bytes (timings/timed :read-decode (edits/read-source-bytes file))]
         {:file file :bytes bytes
          :hash (baseline/fingerprint-bytes bytes 0 (alength bytes))}))
     sources)
    (catch java.io.IOException _ nil)))

(defn- editor-body-files [inputs opts target scan-cache]
  (let [component (incremental/focused-component inputs opts target scan-cache)]
    ;; All declarations are indexed before bodies run. Earlier bodies can
    ;; contribute inferred returns. Later ones cannot change an observation
    ;; already recorded for the target, but they can contain references.
    (if (and target (not (::check/capture-references opts)))
      (loop [remaining (seq inputs) prefix #{}]
        (if-let [{:keys [file]} (first remaining)]
          (let [prefix (cond-> prefix (or (nil? component) (contains? component file)) (conj file))]
            (if (= target file) prefix (recur (next remaining) prefix)))
          component))
      component)))

(defn- binding-labels [observations]
  ;; Cache only short display strings. The editor may request a different
  ;; viewport without changing the document or any project input.
  (->> observations
       (group-by :pos)
       (keep (fn [[{:keys [end-row end-col]} entries]]
               (when (and end-row end-col (every? #(not (#{:unknown :any :never} (:t (:type %)))) entries))
                 (let [type (apply t/union (map :type entries))
                       label (binding [t/*cur-ns* (:ns (first entries))]
                               (t/show (if (= :lit (:t type)) (t/lit-prim (:val type)) type)))]
                   (when (and (<= (count label) 64) (not (str/includes? label "t/unknown")))
                     {:at [end-row end-col] :type label})))))
       (sort-by :at)
       vec))

(defn- signature-size [{:keys [name arities]}]
  (reduce (fn [n {:keys [params rest ret]}]
            (+ n (count ret) (count rest) (transduce (map count) + params)))
          (count name) arities))

(defn- hover-labels [result]
  ;; A type can retain a large inference graph. Keep only positions and
  ;; rendered text for one document, with separate entry and text budgets.
  (let [types (:types result)
        calls (::check/hover-callables result)]
    (when (<= (+ (count types) (count calls)) 8192)
      (let [remaining (volatile! 524288)
            labels (fn [entries calls?]
                     (reduce (fn [acc {:keys [pos ns type name] :as entry}]
                               (cancellation/checkpoint!)
                               (let [label (binding [t/*cur-ns* ns] (t/show type))
                                     signature (when calls? (signature-help/prepare entry))
                                     size (+ (count label) (count (str name)) (if signature (signature-size signature) 0))]
                                 (if (neg? (vswap! remaining - size))
                                   (reduced nil)
                                   (conj acc (cond-> {:pos pos :label label}
                                               name (assoc :name (str name))
                                               signature (assoc :signature signature))))))
                             [] entries))]
        (when-let [expressions (labels types false)]
          (when-let [callables (labels calls true)]
            {:expressions expressions :callables callables}))))))

(defn- document-labels [result location]
  ;; Keep inference graphs out of the session. If a document exceeds a
  ;; budget, answer this request directly and skip caching its views.
  (when (and (<= (transduce (map count) + (::check/highlights result)) 8192)
             (<= (count (::inlay-hints result)) 8192))
    (let [report (select-keys result [::check/highlights ::inlay-hints])]
      (if (::check/hover-file location)
        (when-let [labels (hover-labels result)] (assoc report ::hover-labels labels))
        report))))

(defn- diagnostic-prefix [files path]
  ;; LSP groups reports by canonical path. A link later in source order
  ;; can contribute to the same document as an earlier regular file.
  (try
    (let [matches? (fn [{:keys [file]}]
                     (cancellation/checkpoint!)
                     (or (= path file) (= path (.getCanonicalPath (io/file file)))))]
      ;; Search backwards in bounded windows. Most pulls near the end
      ;; finish in the small sequential tail without submitting work.
      (loop [end (count files) window 32]
        (when (pos? end)
          (let [start (max 0 (- end window))
                matches (parallel/ordered-mapv matches? (subvec files start end))
                index (.lastIndexOf ^java.util.List matches true)]
            (if (neg? index)
              (recur start 512)
              (let [limit (+ start index 1)]
                (when (< limit (count files)) limit)))))))
    (catch IOException _ nil)))

(defn- remember-document [history path relative {:keys [key report limit]}]
  ;; Keep only this document's diagnostics for undo. Other file names
  ;; are needed to detect links that now refer to the requested document.
  (let [diagnostics (:diagnostics report)
        selected (into [] (comp (filter #(= relative (:file %))) (take 257)) diagnostics)]
    (when (and (<= (count selected) 256)
               (<= (reduce + 0 (map #(count (:message %)) selected)) 131072))
      (let [others (disj (into #{} (map :file) diagnostics) relative)]
        (when (<= (count others) 2048)
          (into [{:key key :path path :limit limit :others others :diagnostics selected}]
                (comp (remove #(= key (:key %))) (take 3)) history))))))

(defn- restored-document [root path key limit history]
  (when-let [entry (some #(when (and (= path (:path %)) (= key (:key %))) %) history)]
    (when (or (nil? (:limit entry)) (and limit (<= limit (:limit entry))))
      ;; A previously unselected diagnostic can belong to the document
      ;; after a symlink is retargeted to identical bytes. Recheck in full.
      (try
        (when-not (some (fn [file]
                          (cancellation/checkpoint!)
                          (and (string? file) (not (str/starts-with? file "classpath:"))
                               (= path (.getCanonicalPath (local-file root file)))))
                        (:others entry))
          {:diagnostics (:diagnostics entry)})
        (catch IOException _ nil)))))

(defn- check-project* [root paths cfg snapshot-mode session-cache classpath-prefetch]
  (cancellation/checkpoint!)
  (let [snapshot? (some? snapshot-mode)
        buffers (::source-buffers cfg)
        location (::type-location cfg)
        editor-query? (::editor-query cfg)
        cli-report? (::cli-report cfg)
        parsed-sources (::parsed-sources cfg)
        diagnostic-cache (::diagnostic-cache cfg)
        diagnostic-path (::diagnostic-path cfg)
        signature-cache (::signature-cache cfg)
        completion-cache (::completion-cache cfg)
        document-cache (::document-cache cfg)
        view-prefix (::view-prefix cfg)
        load-time-index-cache (::load-time-index-cache cfg)
        decoded-cache (::decoded-cache cfg)
        dependency-scan-cache (::dependency-scan-cache cfg)
        previous (some-> parsed-sources deref)
        cfg (cond-> (dissoc cfg ::parsed-sources ::diagnostic-path ::check/diagnostic-limit ::diagnostic-cache
                           ::signature-cache ::completion-cache ::document-cache ::view-prefix ::source-buffers
                           ::type-location ::editor-query ::cli-report
                           ::decoded-cache ::dependency-scan-cache ::load-time-index-cache)
              (true? (:clj-kondo-lint-as cfg)) (merge (read-kondo-lint-as root)))
        roots (source-roots root paths cfg)
        scan-gaps (volatile! [])
        scan-start (timings/start)
        sources (source-files roots (fn [path error]
                                     (vswap! scan-gaps conj {:file (str path)
                                                            :reason (cond
                                                                      (::source-tree/unresolved-link (ex-data error)) :unresolved-link
                                                                      (instance? NoSuchFileException error) :missing-path
                                                                      :else :source-scan-error)})))
        _ (timings/elapsed! :discovery scan-start)
        buffer-snapshots (when (seq buffers) (resolve-source-buffers root sources buffers))
        sources (if buffer-snapshots (sort (into (set sources) (keys buffer-snapshots))) sources)
        type-file (when location
                    (let [path (local-file root (:file location))]
                      (or (find-source-path sources (str path))
                          (some #{(str (.normalize (.toPath path)))} sources))))
        overrides (merge (::source-overrides cfg) buffer-snapshots)
        coverage-files (when (::check/coverage cfg) (mapv parse-coverage-file sources))
        capture-sources? (or (::capture-sources cfg) (some? buffer-snapshots))
        incremental? (and (true? (:incremental cfg)) (::check/diagnostics-only cfg)
                          (not snapshot?) (not (:track-uses cfg)) (not coverage-files))
        report-cache? (and cli-report? incremental? (not buffers) (not location) (not parsed-sources)
                           (empty? overrides) (not (::edit-context cfg)) (not (effects/active? [] cfg)))
        dependency-snapshots (dependency-sources/snapshots cfg)
        dependency-fingerprints (dependency-sources/fingerprints dependency-snapshots)
        cfg (cond-> cfg
              (seq dependency-fingerprints) (assoc ::dependency-fingerprints dependency-fingerprints))
        cache-opts (dissoc cfg ::capture-sources)
        rel (project-relative root)
        read-opts {:hash? (or incremental? (some? parsed-sources))
                   :editor-hashes? (and session-cache parsed-sources
                                        (not (or snapshot? (::require-utf8 cfg) (::edit-context cfg))))
                   :capture-sources? capture-sources?
                   :require-utf8? (or (::require-utf8 cfg) (= :required snapshot-mode))
                   :partial-files (cond
                                    location (cond-> (if type-file #{type-file} #{})
                                               editor-query? (into (keys buffer-snapshots)))
                                    diagnostic-cache (set (keys buffer-snapshots)))
                   :recover? (not (or (= :required snapshot-mode) (::edit-context cfg)))}
        {:keys [inputs files contracts cache reader-diagnostics dependency-inputs report]}
        (incremental/with-module-fingerprint
         (and incremental? (not (effects/active? [] cfg)))
         (fn [module-prefetch]
           (let [candidate (when report-cache? (timings/timed :cache (incremental/read-candidate root check-cache-path decoded-cache)))
                 report-files (incremental/report-inputs candidate root sources (boolean capture-sources?))
                 snapshots (when report-files (timings/timed :inputs (read-source-snapshots sources)))
                 matching-sources? (and snapshots (incremental/same-snapshot? candidate snapshots))
                 saved-contracts (when matching-sources? (timings/timed :contracts (load-project-contracts root cfg report-files)))
                 report (when saved-contracts
                          (timings/timed :cache (incremental/cached-report candidate cache-opts saved-contracts module-prefetch)))]
             (if report
               {:report (assoc report :incremental {:checked 0 :reused (count sources)})}
               (let [overrides (if snapshots (into {} (map (juxt :file identity)) snapshots) overrides)
                     inputs (when-not coverage-files (timings/timed :inputs (read-check-inputs sources overrides previous read-opts)))
                     _ (when parsed-sources
                         (reset! parsed-sources
                                 (into {} (keep (fn [{:keys [file hash source diagnostic]}]
                                                  (when (and source (nil? diagnostic))
                                                    (let [saved (get previous file)]
                                                      [file (if (identical? source (:source saved))
                                                              saved {:hash hash :source source})])))) inputs)))
                     reader-diagnostics (into [] (keep :diagnostic) inputs)
                     files (into [] (keep :source) (or coverage-files inputs))
                     _ (cancellation/checkpoint!)
                     dependency-inputs (when (seq dependency-snapshots)
                                         (timings/timed :inputs (dependency-sources/read-sources dependency-snapshots files)))
                     contracts (or saved-contracts (timings/timed :contracts (load-project-contracts root cfg files)))
                     cache (when (and incremental? (empty? reader-diagnostics) (empty? (:diagnostics dependency-inputs))
                                      (not (effects/active? files cfg)))
                             (timings/timed :cache
                               (if report-cache?
                                 (incremental/open-candidate candidate inputs cache-opts contracts module-prefetch
                                                             dependency-scan-cache)
                                 (incremental/open-cache root check-cache-path inputs cache-opts contracts module-prefetch
                                                         decoded-cache dependency-scan-cache))))]
                 {:inputs inputs :files files :contracts contracts :cache cache
                  :reader-diagnostics reader-diagnostics :dependency-inputs dependency-inputs})))))
        session-key (when (and session-cache (not incremental?) (empty? @scan-gaps)
                               (empty? reader-diagnostics) (empty? (:diagnostics dependency-inputs))
                               (not (effects/active? files cfg)))
                      (when-let [key (incremental/diagnostic-session-key root inputs cache-opts contracts classpath-prefetch)]
                        [key location]))
        previous-report (when session-key @session-cache)
        saved (when (and session-key (= session-key (:key previous-report))) previous-report)
        document-pull? (and session-key diagnostic-cache diagnostic-path (not snapshot?))
        ;; A second pull beyond the cached prefix fills the entire project,
        ;; so walking through documents cannot cause a check per document.
        limit (when (and diagnostic-cache diagnostic-path (not incremental?)
                         (not snapshot?) (not location) (not coverage-files)
                         (empty? reader-diagnostics) (empty? @scan-gaps)
                         (or (nil? saved) (:limit saved)) (<= 32 (count files)))
                (diagnostic-prefix files diagnostic-path))
        diagnostic-limit (when-not saved limit)
        report (or report (when (or (nil? (:limit saved))
                                    (and limit (<= limit (:limit saved))))
                            (:report saved))
                   (when (and document-pull? (not saved))
                     (restored-document root diagnostic-path session-key limit (:history previous-report))))]
    (cancellation/checkpoint!)
    (if report
      (assoc report :source-coverage (source-coverage rel sources sources @scan-gaps nil nil))
      (let [complete-snapshot? (and snapshot? (empty? @scan-gaps) (empty? reader-diagnostics)
                                      (empty? (:diagnostics dependency-inputs)))
              policy-paths (when (or complete-snapshot? (::edit-context cfg)) (mapv rel roots))
              source-inputs (when capture-sources?
                              (into {} (keep (fn [{:keys [file source] :as input}]
                                              (when source [(rel file) (dissoc input :source :hash :diagnostic)]))) inputs))
              context (when (::edit-context cfg) (edit-context root policy-paths cfg contracts))
              ;; Only the editor report discards project diagnostics. Its declarations
              ;; still come from every file, and reader errors still mark it partial.
              focused-files (when (and editor-query? (not snapshot?) (not coverage-files) (not (:track-uses cfg))
                                       (not cache) (not (::edit-context cfg)) (empty? reader-diagnostics)
                                       (not (effects/active? files cfg)))
                              (editor-body-files inputs (assoc cfg :extern-contracts contracts)
                                                 type-file dependency-scan-cache))
              prefix (when (and session-key classpath-prefetch (not saved) (<= 64 (count files))
                                (or document-pull? (and view-prefix (seq focused-files))))
                       ;; Focused views can omit unrelated earlier files. Their
                       ;; selected set is part of the key, separate from pulls.
                       (let [path (if document-pull? diagnostic-path type-file)
                             index (if document-pull?
                                     (dec (or diagnostic-limit (count files)))
                                     (first (keep-indexed #(when (= path (:file %2)) %1) files)))
                             source (when index (nth files index))]
                         (when (and source (= path (:file source)) (vector? (:forms source)))
                           (let [others (assoc-in inputs [index :sha256] "")]
                             (when-let [key (incremental/diagnostic-session-key
                                             root others
                                             ;; Earlier bodies never capture callables. Keep the flag
                                             ;; in the display key, where it affects the actual answer.
                                             (cond-> cache-opts view-prefix (dissoc ::check/capture-callables))
                                             contracts classpath-prefetch)]
                               {:key [key focused-files] :source source
                                :guards-only? (or (< index 63) (and view-prefix (< (count focused-files) 64)))
                                :previous (if view-prefix @view-prefix (:prefix previous-report))
                                :result (volatile! nil)})))))
              checked (check/check-files files (cond-> (assoc cfg :extern-contracts contracts ::check/project-relative rel)
                                                 (and (or cli-report? diagnostic-cache)
                                                      (not incremental?) (::check/diagnostics-only cfg)
                                                      (not (or location coverage-files (:track-uses cfg)
                                                               (effects/active? files cfg))))
                                                 (assoc ::check/parallel-bodies true)
                                                 (seq (:files dependency-inputs)) (assoc ::check/dependency-files (:files dependency-inputs))
                                                 location (assoc ::check/type-query (assoc location :file type-file))
                                                 (and (or editor-query? session-key) load-time-index-cache)
                                                 (assoc ::env/load-time-index-cache load-time-index-cache)
                                                 diagnostic-limit (assoc ::check/diagnostic-limit diagnostic-limit)
                                                 prefix (assoc ::check/editor-prefix prefix)
                                                 focused-files (assoc ::check/body-files focused-files)
                                                 cache (assoc ::check/body-cache
                                                              (select-keys cache [:keys :previous :previous-guard-results]))
                                                 (or (seq reader-diagnostics) (seq (:diagnostics dependency-inputs)))
                                                 (assoc ::check/reader-diagnostics (into reader-diagnostics (:diagnostics dependency-inputs)))
                                                 complete-snapshot? (assoc ::check/capture-trust-sites true)
                                                 coverage-files (assoc ::check/coverage-gaps
                                                                       (concat (keep :gap coverage-files)
                                                                               (for [{:keys [file pos]} (:diagnostics dependency-inputs)]
                                                                                 {:file file :pos pos :reason :unreadable-dependency-source})
                                                                               (distinct @scan-gaps)))))
              {:keys [reused] :as cache-result} (when cache (::check/body-cache checked))
              res (cond-> (dissoc checked ::check/body-cache)
                    cache-result (assoc :incremental {:checked (- (count files) reused) :reused reused}))
              result (cond-> (-> res
                                 (update :diagnostics
                                         (partial mapv
                                                  (fn [diagnostic]
                                                    (let [d (relative-diagnostic rel diagnostic)
                                                          sha (get-in source-inputs [(:file d) :sha256])]
                                                      ;; Fix verification requires a complete project parse.
                                                      (cond-> d
                                                        (and sha (seq (:fixes d))
                                                             (not (and diagnostic-cache (seq reader-diagnostics))))
                                                        (assoc :file-sha sha))))))
                                 (update :types (fn [ts]
                                                  (mapv (fn [entry]
                                                          (cond-> (update entry :file rel)
                                                            (:refinements entry) (update :refinements #(mapv (fn [fact] (update fact :file rel)) %))))
                                                        ts)))
                                 (update :uses (fn [uses] (mapv #(update % :file rel) uses)))
                                 (update :spec-uses (fn [uses] (mapv #(update % :file rel) uses)))
                                 (assoc :files (count (or inputs files))))
                       inputs (assoc :source-coverage
                                     (source-coverage rel sources
                                                      (if (seq reader-diagnostics)
                                                        (into [] (comp (remove :diagnostic) (map :file)) inputs)
                                                        (mapv :file files))
                                                      @scan-gaps reader-diagnostics (:diagnostics dependency-inputs)))
                       source-inputs (assoc ::source-inputs source-inputs)
                       (::check/key-completion location)
                       (assoc ::completion-fields (key-completion/prepare (:env res) (:ns location)
                                                                         (::check/key-sources res) (:key-kind location)))
                       (::check/inlay-hints location) (assoc ::inlay-hints (binding-labels (::check/bindings res)))
                       signature-cache (assoc ::signature (signature-help/prepare (::check/callable res)))
                       type-file (assoc ::type-file (rel type-file))
                       (contains? buffer-snapshots type-file) (assoc ::buffer-sha (:sha256 (get buffer-snapshots type-file)))
                       (and location (seq reader-diagnostics)) (assoc ::partial-source true)
                       (seq (::check/definitions res)) (update ::check/definitions #(mapv (fn [entry] (update entry :file rel)) %))
                       (seq (::check/references res)) (update ::check/references #(mapv (fn [entry] (update entry :file rel)) %))
                       context (assoc ::edit-context context)
                       (:effects res) (update-in [:effects :functions] #(mapv (fn [entry] (update entry :file rel)) %))
                       (:coverage res) (update :coverage #(assoc (relative-coverage rel %)
                                                                 :files (mapv rel sources)
                                                                 :source-hashes (into (sorted-map)
                                                                                      (keep (fn [{:keys [file hash]}]
                                                                                              (when hash [(rel file) hash])))
                                                                                      coverage-files)))
                       (:ignore-audit res)
                       (update-in [:ignore-audit :suppressed]
                                  (fn [entries]
                                    (mapv #(-> % (update :diagnostic (partial relative-diagnostic rel)) (update-in [:directive :file] rel))
                                          entries)))
                       (:track-uses cfg) (assoc :contracts (project-contracts/index res rel))
                       complete-snapshot? (as-> checked
                                     (let [policy (assoc (baseline-policy root policy-paths cfg contracts)
                                                         :strict-namespaces (mapv #(select-keys % [:namespace :mode]) (:strict-namespaces checked)))]
                                       (-> checked
                                           (assoc ::snapshot (baseline/snapshot files rel policy checked))
                                           (dissoc ::check/trust-sites)))))]
        (cancellation/checkpoint!)
        (when session-key
          ;; Hover and completion use different synthetic inputs and display keys.
          ;; Retain just one bounded set of earlier bodies across all views.
          (when (and view-prefix prefix) (reset! view-prefix @(:result prefix)))
          ;; Cache only display data. The result also carries source text and analysis state.
          (when-let [report (if document-cache
                              (document-labels result location)
                              (select-keys result (cond signature-cache [::signature]
                                                        completion-cache [::completion-fields]
                                                        :else [:diagnostics])))]
            (let [entry (cond-> {:key session-key :report report}
                          diagnostic-limit (assoc :limit diagnostic-limit)
                          (and document-pull? prefix @(:result prefix)) (assoc :prefix @(:result prefix)))
                  history (when document-pull?
                            (remember-document (:history previous-report) diagnostic-path (rel diagnostic-path) entry))]
              (reset! session-cache (cond-> entry history (assoc :history history))))))
        (when cache-result
          (timings/timed :cache
            (incremental/publish-cache!
              cache
              (cond-> cache-result
                report-cache?
                (assoc :report {:root (str root) :files (mapv #(select-keys % [:file :ns]) files)
                                :capture-shas? (boolean capture-sources?)
                                :result (select-keys result [:diagnostics :trust :files :strict-namespaces
                                                             :suppressed-warnings :ignore-audit])})))))
        result))))

(defn- check-project [root paths cfg snapshot-mode]
  (let [session-cache (or (::diagnostic-cache cfg) (::signature-cache cfg)
                          (::completion-cache cfg) (::document-cache cfg))]
    (if (and session-cache (not (:incremental cfg)))
      (incremental/with-session-classpath #(check-project* root paths cfg snapshot-mode session-cache %))
      (check-project* root paths cfg snapshot-mode session-cache nil))))

(defn run-baseline [root paths opts]
  (let [cfg (assoc (configured-options root opts) ::check/diagnostics-only true)
        checked (check-project root paths cfg :required)]
    (when (zero? (:files checked))
      (throw (ex-info "cannot snapshot a project without source files" {})))
    (or (::snapshot checked)
        (throw (ex-info "cannot snapshot a project with incomplete source inputs" {})))))

(defn run-coverage [root paths opts]
  (:coverage (check-project root paths (assoc (configured-options root opts)
                                             ::check/coverage true ::check/diagnostics-only true) nil)))

(defn- validate-check-paths! [root paths]
  (when-not (.isDirectory (io/file root))
    (throw (ex-info (str "project root is not a directory: " root) {::usage-error true})))
  (when-let [missing (first (remove #(.exists ^java.io.File (local-file root %)) paths))]
    (throw (ex-info (str "source path does not exist: " missing) {::usage-error true}))))

(defn run-check
  "Checks paths relative to root. The :config-file option selects an alternate typespec.edn."
  [root paths opts]
  (let [cfg (cond-> (assoc (configured-options root opts) ::cli-report (true? (::cli-report opts)))
              (seq (::source-buffers opts)) (assoc :baseline nil :incremental false))
        _ (when (and (::cli-report cfg) (empty? paths)
                     (not (seq (::source-buffers opts))) (some? (:paths cfg)))
            (let [configured (:paths cfg)]
              (when-not (and (or (sequential? configured) (set? configured))
                             (every? string? configured))
                (throw (ex-info "configured :paths must be a collection of path strings" {::usage-error true})))
              (validate-check-paths! root configured)))
        path (:baseline cfg)
        checked (check-project root paths cfg (when (some? path) :compare))]
    (cond-> (dissoc checked ::snapshot)
      (some? path)
      (assoc :baseline
             (if-let [snapshot (::snapshot checked)]
               (try
                 (baseline/compare-snapshots (baseline/read-snapshot (io/file root path)) snapshot)
                 (catch Exception e
                   (baseline/incompatible (str "cannot use baseline " path ": " (.getMessage e)))))
               (baseline/incompatible "baseline comparison requires complete source inputs"))))))

(defn- diagnostic-frequencies [result]
  (frequencies (map #(select-keys % [:file :code :severity :message :reasons])
                    (concat (:diagnostics result) (map :diagnostic (get-in result [:ignore-audit :suppressed]))))))

(def ^:private scope-rank {:checked 0 :checked-with-trust 1 :incomplete 2 :failed 3})

(defn- scope-preserved? [before after]
  (let [shape (fn [scopes]
                (mapv #(-> % (dissoc :status)
                           (update :dependencies (fn [deps] (mapv (fn [dep] (dissoc dep :status)) deps))))
                      scopes))
        ranks (fn [scopes]
                (mapcat (fn [scope] (map (comp scope-rank :status) (cons scope (:dependencies scope)))) scopes))]
    (and (= (shape before) (shape after))
         (every? true? (map <= (ranks after) (ranks before))))))

(defn- verified-edit? [before after diagnostic]
  (let [old-counts (diagnostic-frequencies before)
        new-counts (diagnostic-frequencies after)
        target (select-keys diagnostic [:file :code :severity :message :reasons])]
    (and (= (:trust before) (:trust after))
         (scope-preserved? (:strict-namespaces before) (:strict-namespaces after))
         (< (get new-counts target 0) (get old-counts target 0))
         (every? (fn [[diagnostic n]] (<= n (get old-counts diagnostic 0))) new-counts))))

(defn- same-source-inputs? [root paths cfg result & [buffers]]
  (let [sources (source-files (source-roots root paths cfg))
        overrides (when (seq buffers) (resolve-source-buffers root sources buffers))
        inputs (vals (::source-inputs result))]
    (and (= (into (set sources) (keys overrides)) (set (map :file inputs)))
         (every? (fn [{:keys [file sha256]}]
                   (= sha256 (:sha256 (or (get overrides file) (edits/read-source file)))))
                 inputs))))

(defn- same-edit-context? [before after]
  (let [{:keys [files] :as context} (::edit-context before)]
    (and (= context (::edit-context after))
         (= files (file-digests (keys files))))))

(defn run-fix
  "Preview one checker-generated edit, or recheck and apply it against an explicit source SHA-256."
  [root paths id {:keys [apply? sha256] :as opts}]
  (let [out (fn [status fields] (assoc fields :version 1 :status status :id id))]
    (try
      (let [{config :data config-sha :sha256 config-file :file} (config-snapshot root (:config-file opts))
            cfg (cond-> (merge config (dissoc opts :apply? :sha256 :config-file)
                               {::capture-sources true ::edit-context true ::check/diagnostics-only true
                                :incremental false :audit-ignores true})
                  (:config-file opts) (assoc ::config-file config-file))
            before (check-project root paths cfg nil)
            diagnostic (first (filter #(= id (:id %)) (:diagnostics before)))
            file (:file diagnostic)
            target (get (::source-inputs before) file)
            fix (edits/safe-fix diagnostic)
            fields {:file file :file_sha (:sha256 target)}]
        (cond
          (not= config-sha (get-in before [::edit-context :files config-file]))
          (out :stale fields)
          (nil? diagnostic) (out :not-found {:message "diagnostic id is absent from the current check"})
          (nil? fix) (out :review (assoc fields :message "diagnostic has no unique safe fix"))
          (not (:lossless? target)) (out :rejected (assoc fields :message "fix requires lossless UTF-8 source"))
          (and apply? (nil? sha256)) (out :rejected (assoc fields :message "applying a fix requires --sha256"))
          (and sha256 (not= sha256 (:sha256 target))) (out :stale fields)
          :else
          (let [fields (assoc fields :fix fix)]
            (if-not apply?
              (out :preview fields)
              (let [replacement (edits/apply-edits (:text target) (:edits fix))
                    overrides (into {} (map (juxt :file identity)) (vals (::source-inputs before)))
                    after (check-project root paths
                                         (assoc cfg ::source-overrides
                                                (assoc overrides (:file target)
                                                       (assoc target :text replacement :sha256 (edits/text-sha replacement))))
                                         nil)]
                (cond
                  (or (not (same-edit-context? before after))
                      (not (same-source-inputs? root paths cfg before)))
                  (out :stale fields)
                  (not (verified-edit? before after diagnostic))
                  (out :rejected (assoc fields :message "edit did not remove the diagnostic without changing other checks"))
                  :else
                  (out (edits/publish! root (:file target) sha256 replacement) fields)))))))
      (catch Exception e
        (if (::usage-error (ex-data e))
          (throw e)
          (out :rejected {:message (or (ex-message e) (.getSimpleName (class e)))}))))))

(defn- editor-fix [root paths opts buffers file id sha]
  (let [{config :data config-sha :sha256} (config-snapshot root)
        cfg (merge config opts
                   {:baseline nil :incremental false :audit-ignores true ::source-buffers buffers
                    ::capture-sources true ::edit-context true ::check/diagnostics-only true})
        before (check-project root paths cfg nil)
        diagnostic (first (filter #(= id (:id %)) (:diagnostics before)))
        target (get-in before [::source-inputs (:file diagnostic)])
        fix (edits/safe-fix diagnostic)]
    (when (and fix (:lossless? target) (= sha (:sha256 target))
               (= file (.getCanonicalPath (io/file (:file target))))
               (= config-sha (get-in before [::edit-context :files (str (io/file root "typespec.edn"))])))
      (let [replacement (edits/apply-edits (:text target) (:edits fix))
            snapshots (into {} (map (juxt :file identity)) (vals (::source-inputs before)))
            edited (assoc target :text replacement :sha256 (edits/text-sha replacement))
            after (check-project root paths
                                 (assoc cfg ::source-buffers (assoc snapshots (:file target) edited))
                                 nil)]
        (when (and (same-edit-context? before after)
                   (same-source-inputs? root paths cfg before buffers)
                   (verified-edit? before after diagnostic))
          fix)))))

(defn run-emit [root paths namespace opts]
  (let [cfg (merge (configured-options root opts) {:baseline nil :levels {} :suppress-warnings {} :audit-ignores true})
        checked (check-project root paths (assoc cfg ::check/diagnostics-only true) nil)
        diagnostics (concat (:diagnostics checked) (map :diagnostic (get-in checked [:ignore-audit :suppressed])))
        blocking (filterv #(or (= :error (:severity %))
                               (#{"TSP210-01" "TSP7031" "TSP9002"} (:code %))) diagnostics)
        relative (project-relative root)]
    (if (seq blocking)
      {:diagnostics blocking}
      (try
        {:bundle (contract-exports/build-bundle (:env checked) namespace cfg relative)
         :diagnostics []}
        (catch clojure.lang.ExceptionInfo error
          (let [{:keys [file pos code]} (ex-data error)]
            {:diagnostics [(externs/diagnostic (if file (relative file) "typespec.edn")
                                               (or code "TSP710-04") (ex-message error) pos)]}))))))

(defn- terminal-message [message]
  ;; Leave machine formats, diagnostic IDs and baselines lossless. Skip
  ;; quoted literals and keep required keys, surrounding types and reasons.
  (if (< (count message) 240)
    message
    (str/replace message #"\"(?:[^\"\\]++|\\.)*+\"|(\(s/keys(?: :req \[[^\[\]\"\n]*+\])? :opt \[)(:[^\[\]\"\n]{160,}+)\]"
                 (fn [[whole prefix fields]]
                   (if fields
                     (let [names (str/split fields #" ")]
                       (if (and (> (count names) 4) (every? #(str/starts-with? % ":") names))
                         (str prefix (str/join " " (take 3 names)) " … +" (- (count names) 3) "]")
                         whole))
                     whole)))))

(defn format-diag [d]
  (format "%s:%d:%d  %s  %s%s" (:file d) (:row (:pos d)) (:col (:pos d)) (:code d) (terminal-message (:message d))
          (str (when (some? (:schema-pointer d)) (str " (JSON pointer #" (:schema-pointer d) ")"))
               (when (= :warning (:severity d)) "  [warning]")
               (when (= :test (:source-kind d)) "  [test]"))))

(defn- known-origin-description [{:keys [reason symbol]}]
  (case reason
    :setting-type-reading-disabled (str "the macro contract for " symbol " does not enable :read-types?")
    :unresolved-setting-getter (str "the setting declaration does not establish a return type for getter " symbol)
    :unresolved-setting-setter (str "the setting declaration does not establish a return type for setter " symbol)
    :unresolved-malli-schema (str "the checker could not resolve this Malli schema" (when symbol (str " (" symbol ")")))
    :malli-schema-reading-disabled "the macro contract does not enable :read-schemas?"
    :untyped-parameter (str "parameter " symbol " has no type")
    :untyped-parameter-pattern "destructured parameter has no input type"
    :untyped-rest-element (str "no element type is known for rest parameter " symbol)
    :unknown-parameter-contract (if symbol
                                  (str "the input contract leaves parameter " symbol " unknown")
                                  "the input contract leaves this destructured parameter unknown")
    :unknown-rest-contract (if symbol
                             (str "the input contract leaves the element type of rest parameter " symbol " unknown")
                             "the input contract leaves this rest parameter's element type unknown")
    :untyped-destructured-field (str "no field type is known for destructured parameter " symbol)
    :unknown-instance-field (str "the value type of field " symbol " is unknown in this implementation")
    :unknown-map-key (str "no value type is known for map key " symbol)
    :missing-map-key-type "no key type is available for this map"
    :missing-map-value-type (if (and symbol (str/starts-with? symbol ":"))
                              (str "spec " symbol " checks map? but leaves the value type unknown")
                              "no value type is available for this map")
    :reduction-analysis-budget "the checker reached its iteration limit while inferring this accumulator"
    :loop-analysis-budget "the checker reached its iteration limit while inferring this loop"
    :unchecked-transducer-invocation "the checker has no result type for this indirect transducer call"
    :unknown-keyword-receiver (str "the type of the value passed to keyword " symbol " is unknown")
    :unresolved-map-selection (str "the checker could not determine which keys select-keys retains"
                                   (when symbol (str " from selector " symbol)))
    :unresolved-map-path-key "the checker could not resolve this computed map key"
    :unresolved-vector-path-index "the checker could not resolve this computed index in the vector lookup path"
    :java-object-parameter (str "the JVM parameter " symbol " is declared as Object")
    :missing-extern (str "external call " symbol " has no type declaration")
    :missing-extern-var (str "external Var " symbol " has no type declaration")
    :unknown-extern-return (str "the declaration of " symbol " leaves its return type unknown")
    :unresolved-inferred-return (str "the checker could not infer the return type of " symbol
                                     " at this arity or isolate a single cause in its body")
    :recursive-return (str "the return type of " symbol " is unknown during recursive inference at this arity")
    :unknown-return-contract (str "the signature of " symbol " leaves its return type unknown")
    :missing-spec-definition (str "the checker has no definition for spec " symbol)
    :missing-core-function-signature (str "the checker lacks a signature for " symbol " as a function value")
    :missing-multimethod-signature (str "multimethod " symbol " has no available callable signature")
    :missing-protocol-return-contract (str "the checker has no return contract for protocol method " symbol " at this arity")
    :missing-source-var-type (str "the checker has no value type for " symbol " at its initializer")
    :untyped-dynamic-var (str "dynamic Var " symbol " has no available value type")
    :untyped-atom-content "this atom starts with nil and has no content type contract"
    :untyped-volatile-content "this volatile has no content type contract"
    :possibly-unbound-var (str "Var " symbol " may be unbound at this read")
    :unknown-var-root (str "the current root value of Var " symbol " is unknown at this update")
    :unknown-java-receiver (str "the receiver type for " symbol " is unknown")
    :ambiguous-java-return (str "candidate overloads of " symbol " give different return types")
    :unresolved-java (str "the JVM contract for " symbol " is unavailable")
    :missing-contract (str "no callable type is available for " symbol)
    :callback-argument-mismatch "the callback result is unknown because an argument failed its contract here"
    :unresolved-value (str "the checker could not resolve the value of " symbol " here")
    :unresolved-call (str "call to " symbol " could not be resolved")
    :unsupported-macro (str "the body of macro " symbol " was skipped")
    nil))

(defn- unknown-description [{:keys [reason] :as origin}]
  (or (known-origin-description origin)
      (str "the type could not be determined here" (when reason (str " (" (name reason) ")")))))

(defn- diagnostic-notes [diagnostic]
  (cond-> (vec (:related diagnostic))
    (:unknown-origin diagnostic)
    (conj (assoc (:unknown-origin diagnostic) :message (unknown-description (:unknown-origin diagnostic))))))

(defn- note-text [{:keys [file pos message schema-pointer]}]
  (str file
       (when (and (:row pos) (:col pos)) (str ":" (:row pos) ":" (:col pos)))
       (when (some? schema-pointer) (str " (JSON pointer #" schema-pointer ")"))
       (when (seq message) (str "  " message))))

(defn format-diagnostic [diagnostic]
  (str/join "\n"
            (cons (format-diag diagnostic)
                  (for [note (diagnostic-notes diagnostic)]
                    (str "  note  " (note-text (assoc note :file (or (:file note) (:file diagnostic)))))))))

(defn- position->range [pos]
  {:start [(:row pos) (:col pos)] :end [(:end-row pos) (:end-col pos)]})

(defn- positioned->json [{:keys [pos] :as entry}]
  (cond-> (dissoc entry :pos) pos (assoc :range (position->range pos))))

(def ^:private unlocated-unknown {:reason :unknown})

(defn- diagnostic-unknown-origin [{:keys [code reasons unknown-origin]}]
  (when (= "TSP210-01" code)
    (or unknown-origin (when (contains? reasons :unknown) unlocated-unknown))))

(defn- type-path->json [path]
  (mapv #(if (ident? %) (str %) %) path))

(defn- diagnostic-json [d]
  (cond-> {:id (:id d) :code (:code d) :severity (name (:severity d)) :file (:file d)
           :range (position->range (:pos d))
           :message (:message d)}
    (:reasons d) (assoc :reasons (vec (sort (map name (:reasons d)))))
    (:missing-cases d) (assoc :missing-cases (:missing-cases d))
    (:type-path d) (assoc :type-path (type-path->json (:type-path d)))
    (:binding-path d) (assoc :binding-path (type-path->json (:binding-path d)))
    (:jvm-candidates d) (assoc :jvm-candidates (:jvm-candidates d))
    (:skipped-macro d) (assoc :skipped-macro (:skipped-macro d))
    (some? (:schema-pointer d)) (assoc :schema-pointer (:schema-pointer d))
    (:file-sha d) (assoc :file_sha (:file-sha d))
    (:related d) (assoc :related (mapv (fn [{:keys [file pos message schema-pointer]}]
                                      (cond-> {:file file :range (position->range pos) :message message}
                                        (some? schema-pointer) (assoc :schema-pointer schema-pointer)))
                                    (:related d)))
    (:fixes d) (assoc :fixes (:fixes d))))

(defn diag->json [d]
  (let [base (assoc (diagnostic-json d) :source-kind (name (:source-kind d :source)))]
    (if-let [origin (diagnostic-unknown-origin d)]
      (assoc base :unknown-origin (positioned->json origin))
      base)))

(defn- ignore-audit->json [audit]
  (update audit :suppressed
          (fn [entries]
            (mapv (fn [{:keys [diagnostic directive]}]
                    {:diagnostic (diag->json diagnostic)
                     :directive (assoc (dissoc directive :pos) :range (position->range (:pos directive)))})
                  entries))))

(defn- baseline->json [report]
  (if (= :incompatible (:status report))
    report
    (-> report
        (update :new-errors #(mapv diag->json %))
        (update :resolved-errors #(mapv diag->json %))
        (update :new-trust-sites
                #(mapv (fn [{:keys [pos] :as site}]
                         (assoc (dissoc site :pos) :range (position->range pos))) %)))))

(defn- coverage->json [report]
  (-> report
      (update :gaps (partial mapv positioned->json))
      (cond-> (:hints report) (update :hints (partial mapv positioned->json)))
      (update :project-diagnostics (partial mapv diagnostic-json))
      (update :expressions
              (fn [sites]
                (mapv (fn [site]
                        (-> (positioned->json site)
                            (update :diagnostics (partial mapv diagnostic-json))
                            (update :type-issues (partial mapv #(update % :path type-path->json)))))
                      sites)))))

(defn- print-coverage [{:keys [version complete percentage summary gaps trust expressions project-diagnostics]} include-trust?]
  (let [{:keys [visited proved failed not-checked type-gaps trusted unclassified-regions]} summary]
    (println (format "Coverage v%d. %d expression(s), %d visited, %d proved." version (:expressions summary) visited proved))
    (println (format "%d failed, %d unchecked, %d with type gaps, %d with trust, %d unclassified region(s)."
                     failed not-checked type-gaps trusted unclassified-regions))
    (cond
      percentage (println (format "%.1f%% proved." percentage))
      (not complete) (println "Source coverage is incomplete."))
    (doseq [{:keys [file pos reason message]} gaps]
      (println (str file (when pos (str ":" (:row pos) ":" (:col pos))) " " (name reason)
                    (when message (str " " message)))))
    (doseq [[reason n] (sort-by key (frequencies (map :reason (mapcat :type-issues expressions))))]
      (println (format "%d type issue(s): %s" n (name reason))))
    (run! #(println (format-diag %)) project-diagnostics)
    (when include-trust?
      (println (str "Trust " (pr-str trust))))))

(defn- print-baseline [{:keys [status code message known-errors new-errors resolved-errors
                               new-trust-sites trust-growth contract-changes]}]
  (if (= :incompatible status)
    (println code message)
    (do
      (println (format "Baseline %s. %d known error(s), %d new, %d resolved."
                       (name status) known-errors (count new-errors) (count resolved-errors)))
      (doseq [diagnostic new-errors]
        (println "TSP840-01 New error" (format-diag diagnostic)))
      (doseq [{:keys [kind file pos subject]} new-trust-sites]
        (println (format "%s:%s:%s  TSP840-02  new %s trust site%s"
                         file (:row pos) (:col pos) (name kind) (if subject (str " " subject) ""))))
      (doseq [[kind {:keys [before after]}] trust-growth]
        (println (format "TSP840-02 %s trust increased from %d to %d" (name kind) before after)))
      (doseq [{:keys [var message]} contract-changes]
        (println "TSP840-03" var message)))))

(defn sig-lines [res ns-sym]
  (binding [t/*cur-ns* ns-sym]
    (let [vars (->> (:vars (:env res))
                    (filter #(= (str ns-sym) (namespace (key %))))
                    (sort-by #(vec ((juxt :row :col) (:pos (val %))))))
          width (apply max 0 (map #(count (name (key %))) vars))]
      (vec (for [[sym v] vars]
             (let [ty (get (:sigs res) sym (:type v))]
               (format (str "%-" width "s  %s   ; from %s") (name sym) (t/show ty)
                       (case (:source v)
                         :sig "t/sig" :fdef "s/fdef"
                         :protocol "defprotocol"
                         :record "defrecord"
                         :extern (str "extern " (:extern/path v)
                                      (when (get-in v [:extern/bundle :pinned]) " (pinned)"))
                         :hints (cond (some :inferred (:arities ty)) "the body"
                                      :else "hints")))))))))

(defn- smallest-observation [entries]
  (let [size (fn [{{:keys [row col end-row end-col]} :pos}] [(- end-row row) (- end-col col)])]
    (first (sort-by size entries))))

(defn type-info-at [res file row col]
  (let [hits (filter (fn [{f :file p :pos}]
                       (and (= f file) (check/position-covers? p row col)))
                     (:types res))]
    (when-let [{:keys [type pos ns refinements]} (smallest-observation hits)]
      (binding [t/*cur-ns* ns]
        (cond-> {:file file :type (t/show type) :range (assoc (position->range pos) :base 1)}
          (seq refinements)
          (assoc :refinements
                 (mapv (fn [{:keys [pos type path] :as fact}]
                         (-> fact (dissoc :pos)
                             (assoc :type (t/show type) :range (assoc (position->range pos) :base 1)
                                    :path (type-path->json path))))
                       refinements))
          (get-in res [::source-inputs file :sha256])
          (assoc :file_sha (get-in res [::source-inputs file :sha256])))))))

(defn type-at [res file row col]
  (:type (type-info-at res file row col)))

(defn run-contract-diff [base-root root paths opts]
  (let [snapshot (fn [path revision]
                   (let [root (.getCanonicalPath (io/file path))
                         result (run-check root paths (assoc opts :track-uses true :baseline nil))]
                     (when (zero? (:files result))
                       (throw (ex-info (str "no source files for " (name revision) " at " root) {})))
                     (when (some #(= "TSP722-01" (:code %)) (:diagnostics result))
                       (throw (ex-info (str "conflicting declarations in " (name revision) " at " root) {})))
                     (assoc result :root root)))
        before (snapshot base-root :baseline)
        after (snapshot root :current)]
    {:version 1
     :changes (contract-diff/compare-projects before after)
     :diagnostics {:before (:diagnostics before) :after (:diagnostics after)}}))

(defn- contracts-diff-cli [base-root root paths opts]
  (let [json? (:json opts)
        report (try
                 (when-not base-root
                   (throw (ex-info "contracts-diff requires a baseline project root" {})))
                 (run-contract-diff base-root root paths (select-keys opts [:strict :strict-nil :suppress-warnings]))
                 (catch Exception e {:version 1 :error (or (.getMessage e) (.getSimpleName (class e)))}))]
    (if json?
      (println (json/write-str (cond-> report
                                (:diagnostics report) (update :diagnostics #(update-vals % (fn [ds] (mapv diag->json ds)))))))
      (prn report))
    (cond (:error report) 2
          (some #(= :breaking (:status %)) (:changes report)) 1
          :else 0)))

(defn- option? [arg]
  (and (str/starts-with? arg "-") (not= "-" arg)))

(defn- option-value [[flag value]]
  (when (or (nil? value) (option? value))
    (throw (ex-info (str flag " requires a value") {::usage-error true})))
  value)

(defn- related-location [value]
  ;; Split from the right so classpath resources and drive letters work.
  (let [[_ path row col] (re-matches #"(.+):([0-9]+):([0-9]+)" value)
        row (some-> row parse-long)
        col (some-> col parse-long)]
    (when-not (and (not (str/blank? path)) row col (pos? row) (pos? col))
      (throw (ex-info "--related expects FILE:LINE:COLUMN with positive line and column numbers"
                      {::usage-error true})))
    [path row col]))

(defn- parse-args [args]
  (loop [args args opts {} rest-args []]
    (if (empty? args)
      [opts rest-args]
      (let [a (first args)]
        (case a
          "--" [opts (into rest-args (rest args))]
          ("--help" "-h") (recur (rest args) (assoc opts :help true) rest-args)
          "--json" (recur (rest args) (assoc opts :json true) rest-args)
          "--sarif" (recur (rest args) (assoc opts :sarif true) rest-args)
          "--errors-only" (recur (rest args) (assoc opts :errors-only true) rest-args)
          "--source-kind" (let [kind (option-value args)]
                            (when-not (#{"source" "test"} kind)
                              (throw (ex-info "--source-kind expects source or test" {::usage-error true})))
                            (recur (drop 2 args) (assoc opts :source-kind (keyword kind)) rest-args))
          "--related" (let [location (related-location (option-value args))]
                        (recur (drop 2 args) (update opts :related-sites (fnil conj #{}) location) rest-args))
          "--focus" (let [path (option-value args)]
                      (when (str/blank? path)
                        (throw (ex-info "--focus expects a file or directory" {::usage-error true})))
                      (recur (drop 2 args) (update opts :focus (fnil conj #{}) path) rest-args))
          "--reason" (let [value (option-value args)]
                       (when-not (re-matches #"[a-z]+(?:-[a-z]+)*" value)
                         (throw (ex-info "--reason expects a diagnostic reason such as accumulator or unknown"
                                         {::usage-error true})))
                       (recur (drop 2 args) (update opts :diagnostic-reasons (fnil conj #{}) (keyword value)) rest-args))
          "--origin" (let [value (option-value args)
                          reason (when (re-matches #"[a-z]+(?:-[a-z]+)*" value) (keyword value))]
                      (when-not (or (= :unknown reason) (known-origin-description {:reason reason}))
                        (throw (ex-info (str "--origin expects a TSP210-01 origin such as untyped-parameter, "
                                             "missing-extern or unknown, got " value)
                                        {::usage-error true})))
                      (recur (drop 2 args) (update opts :origins (fnil conj #{}) reason) rest-args))
          "--code" (let [code (option-value args)]
                     (when-not (re-matches #"TSP(?:[0-9]{4}|[0-9]{3}-[0-9]{2})" code)
                       (throw (ex-info "--code expects a diagnostic code such as TSP2345 or TSP210-01"
                                       {::usage-error true})))
                     (recur (drop 2 args) (update opts :codes (fnil conj #{}) code) rest-args))
          "--slow-forms"
          (let [limit (parse-long (option-value args))]
            (when-not (and limit (<= 1 limit 100))
              (throw (ex-info "--slow-forms expects an integer from 1 to 100" {::usage-error true})))
            (recur (drop 2 args) (assoc opts :slow-forms limit :extended-diagnostics true) rest-args))
          ("--extended-diagnostics" "--extendedDiagnostics")
          (recur (rest args) (assoc opts :extended-diagnostics true) rest-args)
          "--summary" (recur (rest args) (assoc opts :summary true) rest-args)
          "--stdin" (recur (rest args) (assoc opts :stdin true) rest-args)
          "--apply" (recur (rest args) (assoc opts :apply? true) rest-args)
          "--sha256" (recur (drop 2 args) (assoc opts :sha256 (option-value args)) rest-args)
          "--strict" (recur (rest args) (assoc opts :strict true) rest-args)
          "--strict-nil" (recur (rest args) (assoc opts :strict-nil true) rest-args)
          "--require-sources" (recur (rest args) (assoc opts :require-sources true) rest-args)
          "--require-complete-sources" (recur (rest args) (assoc opts :require-complete-sources true) rest-args)
          "--incremental" (recur (rest args) (assoc opts :incremental true) rest-args)
          "--no-incremental" (recur (rest args) (assoc opts :incremental false) rest-args)
          "--effects" (recur (rest args) (assoc opts :effects true) rest-args)
          "--trust" (recur (rest args) (assoc opts :coverage-trust true) rest-args)
          "--show-suppressed-warnings" (recur (rest args) (assoc opts :suppress-warnings {}) rest-args)
          "--audit-ignores" (recur (rest args) (assoc opts :audit-ignores true) rest-args)
          "--root" (recur (drop 2 args) (assoc opts :root (option-value args)) rest-args)
          "--config" (recur (drop 2 args) (assoc opts :config-file (option-value args)) rest-args)
          (if (option? a)
            (throw (ex-info (str "unknown option " a) {::usage-error true}))
            (recur (rest args) opts (conj rest-args a))))))))

(defn- source-coverage->json [coverage]
  (update coverage :gaps (partial mapv positioned->json)))

(defn- repeated-origin-symbols [origins origin?]
  (->> origins
       (filter origin?)
       (group-by :symbol)
       (keep (fn [[symbol entries]]
               (let [locations (count (into #{} (map (juxt :file :pos)) entries))]
                 (when (> locations 1)
                   {:symbol symbol :count (transduce (map :count) + entries) :locations locations}))))
       (sort-by (juxt (comp - :count) :symbol))
       vec))

(defn- skipped-macro-origin? [{:keys [reason symbol]}]
  (and (= :unsupported-macro reason) symbol (pos? (or (str/index-of symbol "/") -1))))

(defn- origins-by-reason [origins]
  (->> origins
       (group-by :reason)
       (map (fn [[reason entries]]
              {:reason reason :count (transduce (map :count) + entries) :origins (count entries)}))
       (sort-by (juxt (comp - :count) :reason))
       vec))

(defn- unknown-summary [diagnostics]
  (let [counts (frequencies (keep diagnostic-unknown-origin diagnostics))]
    (when (seq counts)
      (let [origins (->> (dissoc counts unlocated-unknown)
                         (map (fn [[origin count]]
                                (let [{:keys [file pos reason symbol]} origin
                                      {:keys [row col end-row end-col]} pos
                                      order [(- count) file row col end-row end-col reason symbol]]
                                  (clojure.lang.MapEntry/create order (assoc origin :count count)))))
                         (sort-by key)
                         (mapv val))
            declarations (repeated-origin-symbols origins #(#{:missing-extern :missing-extern-var} (:reason %)))
            skipped-macros (repeated-origin-symbols origins skipped-macro-origin?)]
        (cond-> {:diagnostics (reduce + (vals counts))
                 :unlocated (get counts unlocated-unknown 0)
                 :origins origins
                 :by-reason (origins-by-reason origins)}
          (seq declarations) (assoc :missing-external-declarations declarations)
          (seq skipped-macros) (assoc :skipped-macros skipped-macros))))))

(defn- unknown-summary->json [summary]
  (update summary :origins (partial mapv positioned->json)))

(def ^:private reason-groups
  [["TSP2531" :nullable-summary] ["TSP2345" :argument-summary] ["TSP2554" :arity-summary]])

(defn- diagnostic-reason [{:keys [reasons]}]
  (if (= 1 (count reasons)) (first reasons) :unclassified))

(defn- reason-summary [diagnostics code]
  (let [groups (group-by diagnostic-reason (filter #(= code (:code %)) diagnostics))]
    (when (seq groups)
      {:diagnostics (reduce + (map count (vals groups)))
       :by-reason (->> groups
                       (map (fn [[reason entries]]
                              {:reason (name reason) :count (count entries)
                               :files (count (into #{} (map :file) entries))
                               :with-fixes (count (filter #(seq (:fixes %)) entries))}))
                       (sort-by (juxt (comp - :count) :reason))
                       vec)})))

(defn- reason-summaries [diagnostics]
  (into {} (keep (fn [[code key]]
                   (when-let [summary (reason-summary diagnostics code)]
                     [key summary]))) reason-groups))

(defn- macro-coverage [diagnostics]
  (let [groups (group-by :skipped-macro (filter :skipped-macro diagnostics))]
    (when (seq groups)
      (let [entries (map (fn [[symbol sites]]
                           {:symbol symbol :calls (count sites)
                            :files (count (into #{} (map :file) sites))})
                         groups)]
        {:skipped (transduce (map :calls) + entries)
         :by-symbol (vec (sort-by (juxt (comp - :calls) :symbol) entries))}))))

(defn- json-array [render entries]
  ;; A lazy seq held by the report would retain its realized head. Convert
  ;; one entry at a time and let data.json handle all values and escaping.
  (reify json/JSONWriter
    (-write [_ out options]
      (.append ^Appendable out "[")
      (loop [xs (seq entries)]
        (when xs
          (json/-write (render (first xs)) out options)
          (when-let [more (next xs)]
            (.append ^Appendable out ",")
            (recur more))))
      (.append ^Appendable out "]"))))

(defn- write-json-line! [report]
  (let [out (BufferedWriter. *out*)]
    (json/write report out)
    (.newLine out)
    (.flush out)))

(defn- source-kind-counts [diagnostics]
  ;; Mixed files can have both kinds. Count visible diagnostics after ignores.
  (reduce (fn [counts {:keys [severity source-kind]}]
            (if-let [field (case severity :error :errors :warning :warnings nil)]
              (update-in counts [(or source-kind :source) field] inc)
              counts))
          {:source {:errors 0 :warnings 0} :test {:errors 0 :warnings 0}}
          diagnostics))

(defn- shared-notes [diagnostics level]
  ;; A single use site can produce multiple diagnostics with the same note.
  ;; Keep their IDs while ranking groups by the number of distinct ranges.
  (let [entries (for [{:keys [file pos code related severity id]} diagnostics
                      :when (and (= level severity) pos)
                      note related
                      :when (get-in note [:pos :row])]
                  [[code (assoc note :file (or (:file note) file))] [file pos] id])]
    (->> (group-by first entries)
         (keep (fn [[[code note] uses]]
                 (when (next uses)
                   (let [n (count (into #{} (map second) uses))]
                     (when (> n 1)
                       {:code code :severity (name level) :note note :use-sites n
                        :diagnostic-ids (into [] (comp (keep peek) (distinct)) uses)})))))
         (sort-by (fn [{:keys [code use-sites] {:keys [file pos message schema-pointer]} :note}]
                    [(- use-sites) code file (:row pos) (:col pos) (:end-row pos) (:end-col pos)
                     schema-pointer message])))))

(defn- shared-notes-json [diagnostics]
  (mapv (fn [group]
          (update group :note #(positioned->json (select-keys % [:file :pos :message :schema-pointer]))))
        (mapcat #(shared-notes diagnostics %) [:error :warning])))

(defn- build-check-report [res collect]
  (let [diagnostics (:diagnostics res)
        summary (unknown-summary diagnostics)
        shared (shared-notes-json diagnostics)
        macros (macro-coverage diagnostics)]
    (cond-> (merge (reason-summaries diagnostics)
                   {:version 1 :diagnostics (collect diag->json diagnostics) :trust (:trust res)
                    :source-kind-counts (source-kind-counts diagnostics)}
                   (select-keys res [:suppressed-warnings :strict-namespaces :incremental :effects]))
      (:source-coverage res) (assoc :source-coverage (source-coverage->json (:source-coverage res)))
      (seq shared) (assoc :shared-notes shared)
      summary (assoc :unknown-summary (unknown-summary->json summary))
      macros (assoc :macro-coverage macros)
      (:ignore-audit res) (assoc :ignore-audit (ignore-audit->json (:ignore-audit res)))
      (:baseline res) (assoc :baseline (baseline->json (:baseline res))))))

(defn- check-report [res]
  (build-check-report res mapv))

(defn- print-source-coverage [{:keys [status found read files gaps require-sources require-complete-sources]}]
  (println (format "Sources %s. Found %d, read %d." (name status) found read))
  (when require-sources
    (println "--require-sources needs at least one .clj or .cljc file."))
  (when require-complete-sources
    (println "--require-complete-sources needs every configured source input to be read successfully."))
  (when (seq files)
    (println "Files read.")
    (doseq [file (take 5 files)]
      (println (str "  " file)))
    (when (> (count files) 5)
      (println (format "  %d more file(s). See --json for all paths." (- (count files) 5)))))
  (when (seq gaps)
    (println "Source input gaps.")
    (doseq [{:keys [file pos reason]} gaps]
      (println (str "  " file (when (:row pos) (str ":" (:row pos) ":" (:col pos))) " (" (name reason) ")")))))

(defn- print-origin-symbols [entries heading label]
  (when (seq entries)
    (println heading)
    (doseq [{:keys [symbol count locations]} (take 5 entries)]
      (println (format "  %s  %d diagnostic(s) at %d location(s)." symbol count locations)))
    (when (> (count entries) 5)
      (println (format "  %d more %s. See --json for all groups." (- (count entries) 5) label)))))

(defn- print-origin-reasons [entries]
  (when (next entries)
    (println "Known causes of unknown types.")
    (doseq [{:keys [reason count origins]} (take 5 entries)]
      (println (format "  %s  %d diagnostic(s) from %d origin(s)." (name reason) count origins)))
    (when (> (count entries) 5)
      (println (format "  %d more cause(s). See --json for the full breakdown." (- (count entries) 5))))))

(defn- print-unknown-summary [{:keys [diagnostics unlocated origins by-reason missing-external-declarations skipped-macros]}]
  (let [repeated (filterv #(> (:count %) 1) origins)
        shown (take 5 repeated)]
    (println (format "Unknown types. %d diagnostic(s), %d known origin(s), %d diagnostic(s) with unknown origin."
                     diagnostics (count origins) unlocated))
    (print-origin-reasons by-reason)
    (when (some :pos shown)
      (println "Repeated origins. Use --related FILE:LINE:COLUMN to see affected diagnostics."))
    (doseq [{:keys [file pos count] :as origin} shown]
      (let [location (if pos (str file ":" (:row pos) ":" (:col pos)) file)]
        (println (format "  %s  %d diagnostic(s), %s" location count (unknown-description origin)))))
    (when (> (count repeated) (count shown))
      (println (format "  %d more repeated origin(s). See --json for all groups." (- (count repeated) (count shown)))))
    (print-origin-symbols missing-external-declarations "Missing declarations for external Vars used in multiple locations."
                          "missing external declaration(s)")
    (print-origin-symbols skipped-macros "Skipped macros used in multiple locations." "skipped macro(s)")))

(defn- print-macro-coverage [{:keys [skipped by-symbol]}]
  (println (format "Skipped %d macro call(s)." skipped))
  (doseq [{:keys [symbol calls files]} (take 5 by-symbol)]
    (println (format "  %s  %d call(s) in %d file(s)." symbol calls files)))
  (when (> (count by-symbol) 5)
    (println (format "  %d more macro(s). See --json for all groups." (- (count by-symbol) 5)))))

(defn- print-shared-notes [diagnostics level]
  (let [repeated (shared-notes diagnostics level)]
    (when (seq repeated)
      (println (str "Shared " (name level) " notes. Use sites, code and location for --related FILE:LINE:COLUMN."))
      (doseq [{:keys [code note use-sites]} (take 5 repeated)]
        (println (format "  %5d  %s  %s" use-sites code (note-text note)))))))

(defn- print-diagnostic-summary [diagnostics filtered?]
  (when (some #(= :test (:source-kind %)) diagnostics)
    (let [{:keys [source test]} (source-kind-counts diagnostics)]
      (println (format "%s%d error(s) and %d warning(s) in source, %d error(s) and %d warning(s) in tests."
                       (if filtered? "Matched " "")
                       (:errors source) (:warnings source) (:errors test) (:warnings test)))))
  (let [files (frequencies (keep #(when (= :error (:severity %)) (:file %)) diagnostics))]
    (when (next files)
      (println (format "Errors in %d files. Use --focus PATH to inspect a file or directory." (count files)))
      (doseq [[file n] (take 5 (sort-by (fn [[file n]] [(- n) file]) files))]
        (println (format "  %5d  %s" n file)))))
  (doseq [[severity heading] [[:error "Errors"] [:warning "Warnings"]]
          :let [groups (group-by :code (filter #(= severity (:severity %)) diagnostics))]
          :when (seq groups)]
    (println (str heading " by code. Count and first example."))
    (doseq [[_ entries] (sort-by (fn [[code entries]] [(- (count entries)) code]) groups)]
      (println (format "  %5d  %s" (count entries) (format-diagnostic (first entries))))))
  (when (seq diagnostics)
    (doseq [[code _] reason-groups
            :let [summary (reason-summary diagnostics code)]
            :when summary]
      (println (str code " by reason. Diagnostics, files and sites with suggested edits."))
      (doseq [{:keys [count files with-fixes reason]} (:by-reason summary)]
        (println (format "  %5d  %5d  %5d  --code %s --reason %s" count files with-fixes code reason))))
    (print-shared-notes diagnostics :error)
    (print-shared-notes diagnostics :warning)
    (println (if filtered?
               "Run without --summary to see every matching diagnostic."
               "Run without --summary to see every diagnostic."))))

(defn- report-path [root file]
  (if (str/starts-with? file "classpath:")
    file
    (.normalize (.toAbsolutePath (.toPath (local-file root file))))))

(defn- focus-filter [root paths]
  ;; Compare components of the reported paths. No extra source discovery
  ;; or filesystem access, including for unsaved buffers and deleted files.
  (let [normalize #(report-path root %)
        roots (mapv normalize (remove #(str/starts-with? % "classpath:") paths))
        resources (filterv #(str/starts-with? % "classpath:") paths)]
    (memoize
     (fn [file]
       (when (string? file)
         (if (str/starts-with? file "classpath:")
           (some #(or (= file %) (str/starts-with? file (str % "/"))) resources)
           (let [^Path path (normalize file)]
             (some #(.startsWith path ^Path %) roots))))))))

(defn- related-filter [root sites]
  (let [path (memoize #(report-path root %))
        targets (into #{} (map (fn [[file row col]] [(path file) row col])) sites)]
    (fn [{:keys [file related unknown-origin]}]
      (let [matches? (fn [{note-file :file {:keys [row col]} :pos}]
                       (when (and row col (or note-file file))
                         (contains? targets [(path (or note-file file)) row col])))]
        (or (and unknown-origin (matches? unknown-origin)) (some matches? related))))))

(defn- select-text-diagnostics [ds {:keys [errors-only codes origins diagnostic-reasons focus related-sites root source-kind]}]
  (let [selected? (when focus (focus-filter root focus))
        related? (when related-sites (related-filter root related-sites))]
    (filterv #(and (or (not errors-only) (= :error (:severity %)))
                   (or (nil? source-kind) (= source-kind (:source-kind % :source)))
                   (or (nil? codes) (contains? codes (:code %)))
                   (or (nil? diagnostic-reasons) (some diagnostic-reasons (:reasons %))
                       (and (contains? diagnostic-reasons :unclassified)
                            (or (= "TSP2531" (:code %))
                                (and codes (#{"TSP2345" "TSP2554"} (:code %))))
                            (= :unclassified (diagnostic-reason %))))
                   (or (nil? origins) (contains? origins (:reason (diagnostic-unknown-origin %))))
                   (or (nil? selected?) (selected? (:file %)))
                   (or (nil? related?) (related? %)))
             ds)))

(defn- check-sarif [root status res collect]
  (let [ds (:diagnostics res)
        summary (unknown-summary ds)
        macros (macro-coverage ds)
        properties (cond-> (assoc (reason-summaries ds)
                                  :source-coverage (source-coverage->json (:source-coverage res))
                                  :source-kind-counts (source-kind-counts ds))
                     summary (assoc :unknown-summary (unknown-summary->json summary))
                     macros (assoc :macro-coverage macros))]
    (assoc-in (sarif/report root status ds
                            (fn [render entries]
                              (collect #(render (assoc % :related (diagnostic-notes %))) entries)))
              [:runs 0 :properties] properties)))

(defn- print-ignored-diagnostics [audit opts]
  (let [hidden (select-text-diagnostics (map :diagnostic (:suppressed audit)) opts)]
    (when (seq hidden)
      (println "Suppressed by t/ignore. Excluded from visible totals.")
      (doseq [d (take 5 (concat (filter #(= :error (:severity %)) hidden)
                                (remove #(= :error (:severity %)) hidden)))]
        (println (str "  " (format-diag d))))
      (when (> (count hidden) 5)
        (println (format "  %d more. See --audit-ignores --json for all directives and reasons."
                         (- (count hidden) 5)))))))

(defn- check-and-print [root paths opts copts]
  (let [res (run-check root paths (cond-> (assoc copts ::check/diagnostics-only true ::require-utf8 true)
                                    (:json opts) (assoc ::capture-sources true)))
        output-start (timings/start)
        empty-gate? (and (:require-sources opts) (zero? (get-in res [:source-coverage :found])))
        partial-gate? (and (:require-complete-sources opts) (= :partial (get-in res [:source-coverage :status])))
        res (cond-> res
              empty-gate? (assoc-in [:source-coverage :require-sources] true)
              partial-gate? (assoc-in [:source-coverage :require-complete-sources] true))
        ds (:diagnostics res)
        audit (:ignore-audit res)
        gate (:baseline res)
        scopes (:strict-namespaces res)
        failed-scope? (some #(#{:failed :incomplete} (:status %)) scopes)
        errors (count (filter #(= :error (:severity %)) ds))
        status (cond
                 (= :incompatible (:status gate)) 2
                 (or empty-gate? partial-gate? failed-scope? (= :failed (:status gate))) 1
                 (= :passed (:status gate)) 0
                 (pos? errors) 1
                 :else 0)]
    (cond
      (:json opts) (write-json-line! (build-check-report res json-array))
      (:sarif opts) (write-json-line!
                     (cond-> (check-sarif root status res json-array)
                       (and (:audit-ignores opts) audit)
                       (assoc-in [:runs 0 :properties :ignore-audit] (ignore-audit->json audit))))
      :else
      (let [filtered? (or (:source-kind opts) (:errors-only opts) (:codes opts) (:diagnostic-reasons opts) (:origins opts) (:focus opts) (:related-sites opts))
            selected (if filtered? (select-text-diagnostics ds (assoc opts :root root)) ds)]
        (when filtered?
          (println (format "Matched %d of %d diagnostic(s). Totals and exit status cover the full check."
                           (count selected) (count ds))))
        (when-not (:summary opts)
          (run! #(println (format-diagnostic %)) selected)
          (println))
        (let [{:keys [cast any ignore guard]} (:trust res)]
          (println (str (format "%d error(s), %d warning(s). Trust: %d cast, %d any, %d ignore."
                                errors (- (count ds) errors) cast any ignore)
                        (when guard (format " %d trusted guard(s)." guard))
                        (when-let [suppressed (:suppressed-warnings res)]
                          (format " %d warning(s) suppressed." suppressed))
                        (when audit
                          (format " %d diagnostic(s) suppressed by %d t/ignore directive(s)."
                                  (count (:suppressed audit)) (:used audit))))))
        (print-source-coverage (:source-coverage res))
        (when (:summary opts) (print-diagnostic-summary selected filtered?))
        (when (:audit-ignores opts) (print-ignored-diagnostics audit (assoc opts :root root)))
        (when-let [summary (unknown-summary selected)] (print-unknown-summary summary))
        (when-let [macros (macro-coverage selected)] (print-macro-coverage macros))
        (doseq [{:keys [namespace mode status]} scopes]
          (println (format "Strict namespace %s (%s): %s" namespace (name mode) (name status))))
        (when-let [{:keys [checked reused]} (:incremental res)]
          (println (format "Incremental check: checked %d file(s), reused %d." checked reused)))
        (when-let [effects (:effects res)]
          (println (format "Effect summaries for %d function(s)." (count (:functions effects)))))
        (when gate (print-baseline gate))))
    (when timings/*stats*
      (flush)
      (timings/elapsed! :output output-start)
      (timings/counts! {:files (get-in res [:source-coverage :read] 0)
                        :reused-files (get-in res [:incremental :reused] 0)
                        :errors errors :warnings (count (filter #(= :warning (:severity %)) ds))}))
    status))

(defn- watched-inputs [root paths cfg]
  (let [sources (source-roots root paths cfg)
        externs (when (vector? (:externs cfg)) (filter string? (:externs cfg)))
        files (mapv #(local-file root %) (concat ["typespec.edn" "deps.edn" ".clj-kondo/config.edn"] externs))]
    {:sources sources
     :files (into files (keep (fn [file]
                               (let [path (str file)]
                                 (when (re-find #"\.cljc?$" path)
                                   (io/file (str/replace path #"\.cljc?$" ".types.edn"))))))
                  sources)}))

(defn- watch-targets [root paths]
  (let [previous (volatile! (watched-inputs root paths {}))]
    (fn []
      (try
        (vreset! previous (watched-inputs root paths (load-config root)))
        ;; Keep watching the configuration while it is being edited.
        (catch Exception _ @previous)))))

(defn- session-opts [opts]
  (assoc opts ::parsed-sources (atom {}) ::decoded-cache (atom nil)
         ::dependency-scan-cache (atom nil) ::load-time-index-cache (atom {})))

(defn- watch-check [root paths opts copts]
  (try
    (check-and-print root paths opts copts)
    (catch InterruptedException e (throw e))
    (catch Exception e
      (let [message (or (ex-message e) (.getSimpleName (class e)))]
        (if (:json opts)
          (println (json/write-str {:version 1 :error message}))
          (binding [*out* *err*] (println message))))))
  (flush))

(defn- check-cli [root args opts copts ^InputStream input]
  (let [stdin? (:stdin opts)
        file (when stdin? (first args))
        paths (if stdin? (next args) args)]
    (validate-check-paths! root paths)
    (when (and stdin? (or (nil? file) (not (re-find #"\.cljc?$" file))
                         (.isDirectory (local-file root file))))
      (throw (ex-info "check --stdin requires a .clj or .cljc file name" {::usage-error true})))
    (let [run #(check-and-print root paths opts
                                (cond-> (assoc copts ::cli-report true)
                                  (:audit-ignores opts) (assoc :audit-ignores true)
                                  stdin? (assoc ::source-buffers {file (edits/source-snapshot (.readAllBytes input))})))]
      (if (:extended-diagnostics opts)
        (timings/run (:json opts) run
                     (when-let [limit (:slow-forms opts)]
                       (let [relative (project-relative root)]
                         {:limit limit
                          :display-file (fn [file]
                                          (let [path (relative file)]
                                            (if (.isAbsolute (io/file path))
                                              (str "<external>/" (.getName (io/file path)))
                                              path)))})))
        (run)))))

(defn- type-at-report [root paths opts file row col]
  (let [result (when (and file (pos-int? row) (pos-int? col))
                 (run-check root paths (assoc opts ::editor-query true
                                                  ::type-location {:file file :row row :col col})))
        type-file (::type-file result)
        info (when type-file (type-info-at result type-file row col))
        callable (::check/callable result)
        definitions (::check/definitions result)
        sha (::buffer-sha result)
        fallback (cond-> {:file file :type nil}
                   sha (assoc :file type-file :file_sha sha))]
    (cond-> (assoc (or info fallback) :version 1)
      (::partial-source result) (assoc :partial true)
      callable (assoc :callable
                      (binding [t/*cur-ns* (:ns callable)]
                        {:name (str (:name callable)) :type (t/show (:type callable))
                         :range (assoc (position->range (:pos callable)) :base 1)}))
      (seq definitions) (assoc :definitions
                               (mapv (fn [{:keys [kind name file pos]}]
                                       {:kind kind :name (str name) :file file
                                        :range (assoc (position->range pos) :base 1)})
                                     definitions)))))

(defn- type-at-cli [root [position & paths] opts copts]
  (let [[_ file row col] (re-matches #"(.+):(\d+):(\d+)" (or position ""))
        row (some-> row parse-long)
        col (some-> col parse-long)
        snapshot (when (:stdin opts)
                   (when-not (and file (pos-int? row) (pos-int? col))
                     (throw (ex-info "type-at --stdin requires FILE:LINE:COL" {::usage-error true})))
                   (edits/source-snapshot (.readAllBytes System/in)))
        copts (cond-> copts
                snapshot (assoc ::source-buffers {file snapshot})
                (:json opts) (assoc ::capture-sources true ::check/capture-refinements true
                                    ::check/capture-definitions true ::check/capture-callables true))
        report (type-at-report root paths copts file row col)]
    (if (:json opts)
      (println (json/write-str report))
      (println (or (:type report) "no expression here")))))

(defn- request-buffers [request]
  (let [{:strs [buffers file text]} request
        snapshot (fn [name content]
                   (when-not (and (string? name) (not (str/blank? name)) (string? content))
                     (throw (ex-info "buffers require nonempty file names and string contents" {})))
                   (edits/source-snapshot (.getBytes ^String content StandardCharsets/UTF_8)))
        snapshots (when (contains? request "buffers")
                    (when-not (map? buffers)
                      (throw (ex-info "buffers must be an object mapping file names to text" {})))
                    (into {} (map (fn [[name content]] [name (snapshot name content)])) buffers))]
    (if (contains? request "text")
      (do
        (when-not (and (string? file) (not (str/blank? file)) (string? text))
          (throw (ex-info "text requires a file and a string buffer" {})))
        (when (contains? snapshots file)
          (throw (ex-info (str "multiple buffers for source file " file) {})))
        (assoc snapshots file (snapshot file text)))
      snapshots)))

(defn- serve-request [root paths copts request]
  (let [{:strs [command file line column]} request
        file? (and (string? file) (not (str/blank? file)))
        buffers (request-buffers request)
        opts (cond-> copts (seq buffers) (assoc ::source-buffers buffers))]
    (case command
      "check" (do
                (when (and (contains? request "file") (not (contains? request "text")))
                  (throw (ex-info "check requires text when a file is supplied" {})))
                (check-report (run-check root paths (assoc opts ::check/diagnostics-only true))))
      "type-at" (do
                    (when-not (and file? (pos-int? line) (pos-int? column))
                      (throw (ex-info "type-at requires file, line, and column" {})))
                    (type-at-report root paths (assoc opts ::check/capture-refinements true
                                                          ::check/capture-definitions true
                                                          ::check/capture-callables true)
                                    file line column))
      (throw (ex-info "expected command check or type-at" {})))))

(defn- serve-response [root paths copts line]
  (let [request (try (json/read-str line :extra-data-fn json/on-extra-throw)
                     (catch Exception _ nil))
        id (get request "id")]
    (assoc (try
             (when-not (map? request)
               (throw (ex-info "expected one JSON request object" {})))
             (serve-request root paths copts request)
             (catch InterruptedException e (throw e))
             (catch Exception e
               {:version 1 :error (or (ex-message e) (.getSimpleName (class e)))}))
           :id id)))

(defn- serve! [root paths copts]
  (let [opts (session-opts (assoc copts ::capture-sources true))]
    (doseq [line (line-seq (io/reader *in*))]
      (println (json/write-str (serve-response root paths opts line)))
      (flush))))

(defn- outline-entry [kind form name-node]
  (when (and (:pos form) (:pos name-node)
             ((if (= :constant kind) qualified-keyword? symbol?) (:val name-node)))
    {:name (str (:val name-node)) :kind kind :range (position->range (:pos form))
     :selection-range (position->range (:pos name-node))}))

(defn- outline-form [file {:keys [op children] :as form}]
  (when (= :list op)
    (let [[head name-node & body] children
          raw (:val head)
          resolved (env/head file form)
          operator (or (when (#{'ns 'def} raw) raw) (t/core-name file raw)
                       (when (qualified-symbol? resolved) resolved))
          kind (case operator
                 ns :namespace
                 (def defonce) :variable
                 (defn defn- defmacro defmulti) :function
                 defmethod :method
                 (defrecord deftype) :class
                 (defprotocol definterface) :interface
                 clojure.spec.alpha/def :constant
                 nil)]
      (when kind
        (when-let [entry (outline-entry kind form name-node)]
          (let [members (case kind
                          :interface (keep (fn [method]
                                             (when (= :list (:op method))
                                               (outline-entry :method method (first (:children method))))) body)
                          :class (let [fields (first body)]
                                   (when (= :vector (:op fields))
                                     (keep #(outline-entry :field % %) (:children fields))))
                          nil)]
            (cond-> entry (seq members) (assoc :children (vec members)))))))))

(defn- editor-syntax [session path buffer]
  (when (re-find #"\.cljc?$" path)
    (let [cached (::parsed-sources session)
          previous (get @cached path)
          {:keys [source hash diagnostic]} (read-check-input path buffer previous
                                                              {:hash? true :partial-files #{path} :recover? true})]
      (when source
        (if (identical? source (:source previous))
          previous
          (let [entry {:source source :hash hash :diagnostic diagnostic}]
            (when-not diagnostic (swap! cached assoc path entry))
            entry))))))

(defn- source-outline [session path buffer]
  (when-let [{:keys [source outline diagnostic] :as entry} (editor-syntax session path buffer)]
    (or outline
        (let [outline {:namespace (str (:ns source))
                       :entries (into [] (keep #(outline-form source %)) (:forms source))}]
          (when-not diagnostic
            (swap! (::parsed-sources session) assoc path (assoc entry :outline outline)))
          outline))))

(defn- selection-path [forms [row col :as cursor]]
  (letfn [(visit [nodes parents]
            (some (fn [{:keys [pos children meta directives]}]
                    ;; Prefix metadata and directives can precede the node's range.
                    (or (when (seq directives) (visit directives parents))
                        (when (seq meta) (visit meta parents))
                        (when (and pos (check/position-covers? pos row col))
                          (let [range (position->range pos)
                                path (if (= range (peek parents)) parents (conj parents range))]
                            (or (visit children path) path)))))
                  nodes))]
    (cancellation/checkpoint!)
    (or (visit forms []) [{:start cursor :end cursor}])))

(defn- editor-selections [session path buffer positions]
  (when-let [forms (get-in (editor-syntax session path buffer) [:source :forms])]
    (mapv #(selection-path forms %) positions)))

(defn- outline-members [{:keys [namespace entries]}]
  (mapcat (fn [{:keys [kind name children] :as entry}]
            (cons (assoc entry :container (when-not (= :namespace kind) namespace))
                  (map #(assoc % :container (str namespace "/" name)) children)))
          entries))

(defn- symbol-match [query terms file {:keys [name container] :as entry}]
  (let [label (.toLowerCase ^String name Locale/ROOT)
        qualified (if (or (nil? container) (str/includes? label "/"))
                    label
                    (str (.toLowerCase ^String container Locale/ROOT) "/" label))]
    (when (every? #(str/includes? qualified %) terms)
      (assoc entry :file file :qualified qualified
             :rank (cond
                     (or (= label query) (= qualified query)) 0
                     (str/starts-with? label query) 1
                     (str/starts-with? qualified query) 2
                     :else 3)))))

(defn- workspace-symbols [session root paths buffers query]
  (cancellation/checkpoint!)
  (let [sources (source-files (source-roots root paths (load-config root)))
        buffers (resolve-source-buffers root sources buffers)
        sources (sort (into (set sources) (keys buffers)))
        query (.toLowerCase ^String (str/trim query) Locale/ROOT)
        terms (remove str/blank? (str/split query #"\s+"))]
    (->> sources
         (mapcat (fn [file]
                   (cancellation/checkpoint!)
                   (keep #(symbol-match query terms file %)
                         (outline-members (source-outline session file (get buffers file))))))
         (sort-by (juxt :rank :qualified :file (comp :start :selection-range)))
         vec)))

(defn- editor-document [root paths opts file]
  ;; All document views use the same snapshot and project identity. A cursor
  ;; move or change of viewport does not affect the cache key.
  (let [text (get-in opts [::source-buffers file :text])
        hover? (and text (<= (count text) 65536))]
    (run-check root paths
               (assoc (dissoc opts ::signature-cache) :baseline nil :incremental false ::editor-query true
                      ::check/capture-callables hover?
                      ::type-location (cond-> {:file file ::check/inlay-hints true ::check/highlights true}
                                        hover? (assoc ::check/hover-file true))))))

(defn- editor-highlights [root paths opts file row col]
  (let [result (editor-document root paths opts file)
        [group other] (filter #(some (fn [pos] (check/position-covers? pos row col)) %)
                              (::check/highlights result))]
    (when-not other (mapv position->range group))))

(defn- editor-references [root paths opts file row col include-declaration?]
  (let [result (run-check root paths
                          (assoc opts :baseline nil :incremental false
                                      ::editor-query true
                                      ::type-location {:file file :row row :col col}
                                      ::check/diagnostics-only true ::check/capture-references true
                                      ::check/include-reference-declaration include-declaration?))]
    (mapv (fn [{:keys [file pos]}] {:file file :range (position->range pos)}) (::check/references result))))

(defn- lsp-diagnostic-data [d]
  (diagnostic-json (cond-> d
                     (:unknown-origin d) (assoc :related (diagnostic-notes d)))))

(defn- editor-hover [session root paths buffers file row col]
  (let [opts (assoc session ::source-buffers buffers ::check/capture-callables true)]
    (if (> (count (get-in buffers [file :text])) 65536)
      (type-at-report root paths (dissoc opts ::document-cache) file row col)
      (let [result (editor-document root paths opts file)
            labels (::hover-labels result)
            hits #(filter (fn [entry] (check/position-covers? (:pos entry) row col)) %)
            calls (hits (or (:callables labels) (::check/hover-callables result)))
            expressions (hits (or (:expressions labels) (:types result)))
            expression (smallest-observation expressions)
            display (fn [{:keys [label ns type pos]}]
                      {:type (or label (binding [t/*cur-ns* ns] (t/show type)))
                       :range (position->range pos)})]
        (cond-> (when expression (display expression))
          (::partial-source result) (assoc :partial true)
          (= 1 (count calls)) (assoc :callable (assoc (display (first calls)) :name (str (:name (first calls))))))))))

(defn- editor-key-completion [session root paths buffers file line column]
  (when-let [{:keys [text row col] :as query}
             (key-completion/query (get-in buffers [file :text]) line column)]
    (let [text (or (signature-help/close-open-forms text) text)
          buffer (edits/source-snapshot (.getBytes ^String text StandardCharsets/UTF_8))
          {:keys [source hash diagnostic]} (read-check-input file buffer nil
                                                              {:hash? true :recover? true :partial-files #{file}})]
      (when-let [query (key-completion/context (:forms source) query)]
        ;; A placeholder key must never leak into ordinary buffer diagnostics.
        (let [shared (::parsed-sources session)
              previous @shared
              parsed (atom (cond-> previous (not diagnostic) (assoc file {:source source :hash hash})))
              opts (assoc session ::parsed-sources parsed ::source-buffers (assoc buffers file buffer)
                          ::editor-query true ::type-location {:file file :row row :col col
                                                               :ns (:ns source) :key-kind (:key-kind query)
                                                               ::check/key-completion (or (:pattern query) true)})
              result (run-check root paths opts)]
          ;; Keep parsed siblings for the next query. Never replace the
          ;; original open document with the synthetic token.
          (compare-and-set! shared previous (cond-> (dissoc @parsed file)
                                              (get previous file) (assoc file (get previous file))))
          (key-completion/items source (::completion-fields result) query))))))

(defn- signature-at-head [session root paths buffers file {:keys [row col]}]
  (if (and (::document-cache session) (<= (count (get-in buffers [file :text])) 65536))
    (let [opts (assoc session ::source-buffers buffers)
          result (editor-document root paths opts file)
          calls (or (get-in result [::hover-labels :callables]) (::check/hover-callables result))
          [call other] (filter #(check/position-covers? (:pos %) row col) calls)]
      ;; Match the single-position query even for ambiguous macro expansions.
      (when (and call (not other))
        (or (:signature call) (signature-help/prepare call))))
    (let [opts (assoc (dissoc session ::document-cache) ::source-buffers buffers ::editor-query true
                      ::check/capture-callables true ::type-location {:row row :col col :file file})
          result (run-check root paths opts)]
      (or (::signature result) (signature-help/prepare (::check/callable result))))))

(defn- editor-signature [session root paths buffers file row col offsets?]
  (loop [session session buffers buffers recover? true]
    (let [parsed (::parsed-sources session)
          previous (get @parsed file)
          buffer (get buffers file)
          {:keys [source hash diagnostic]} (read-check-input file buffer previous
                                                              {:hash? true :recover? true
                                                               :partial-files (when recover? #{file})})]
      (when (and source (not diagnostic) (not (identical? source (:source previous))))
        (swap! parsed assoc file {:source source :hash hash}))
      (if-let [{:keys [head] :as site} (signature-help/call-site (:forms source) row col)]
        (let [callable (signature-at-head session root paths buffers file head)]
          (when (= head (:pos callable))
            (signature-help/report site callable offsets?)))
        (when (and recover? (= "TSP9005" (:code diagnostic)))
          (when-let [text (signature-help/close-open-forms (:text buffer))]
            ;; Keep the repaired syntax out of the session's parsed sources.
            (recur (assoc session ::parsed-sources (atom @parsed))
                   (assoc buffers file (edits/source-snapshot (.getBytes ^String text StandardCharsets/UTF_8)))
                   false)))))))

(defn- lsp! [root paths copts explicit-root? input output]
  (let [session (session-opts (assoc copts :baseline nil ::capture-sources true))
        diagnostic-cache (atom nil)
        diagnostics-for (fn [path root buffers]
                          (let [opts (assoc session ::source-buffers buffers ::check/diagnostics-only true
                                            ::diagnostic-cache diagnostic-cache ::diagnostic-path path)]
                            (:diagnostics (run-check root paths opts))))
        views (assoc session ::view-prefix (atom nil))
        document-session (assoc views ::document-cache (atom nil))
        signature-session (assoc document-session ::signature-cache (atom nil))
        completion-session (assoc views ::completion-cache (atom nil))]
    (lsp/serve! input output
                {:default-root root :root (when explicit-root? root)
                 :diagnostics (partial diagnostics-for nil)
                 :diagnostics-for diagnostics-for
                 :diagnostic-data lsp-diagnostic-data
                 :verify-fix (fn [root buffers file id sha] (editor-fix root paths copts buffers file id sha))
                 :selections (partial editor-selections session)
                 :symbols (fn [file snapshot] (:entries (source-outline session file snapshot)))
                 :hover (fn [root buffers file row col] (editor-hover document-session root paths buffers file row col))
                 :inlay-hints (fn [root buffers file]
                                (::inlay-hints (editor-document root paths (assoc document-session ::source-buffers buffers) file)))
                 :completion (fn [root buffers file row col]
                               (editor-key-completion completion-session root paths buffers file row col))
                 :signature-help (fn [root buffers file row col offsets?]
                                   (editor-signature signature-session root paths buffers file row col offsets?))
                 :highlights (fn [root buffers file row column]
                               (editor-highlights root paths (assoc document-session ::source-buffers buffers)
                                                  file row column))
                 :references (fn [root buffers file row column include-declaration?]
                               (editor-references root paths (assoc session ::source-buffers buffers)
                                                  file row column include-declaration?))
                 :workspace-symbols (fn [root buffers query] (workspace-symbols session root paths buffers query))
                 :inspect (fn [root buffers file line column refinements?]
                            (type-at-report root paths
                                            (assoc session ::source-buffers buffers
                                                   ::check/capture-refinements refinements?
                                                   ::check/capture-definitions true
                                                   ::check/capture-callables true)
                                            file line column))})))

(defn- dispatch-command [opts cmd more]
  (when (and (:extended-diagnostics opts) (not= "check" cmd))
    (throw (ex-info (str (if (:slow-forms opts) "--slow-forms" "--extended-diagnostics")
                         " is supported by check") {::usage-error true})))
  (doseq [[key flag] [[:summary "--summary"] [:source-kind "--source-kind"] [:errors-only "--errors-only"] [:codes "--code"] [:origins "--origin"]
                      [:diagnostic-reasons "--reason"] [:focus "--focus"] [:related-sites "--related"]]
          :when (get opts key)]
    (when-not (= "check" cmd)
      (throw (ex-info (str flag " is supported by check") {::usage-error true})))
    (when (or (:json opts) (:sarif opts))
      (throw (ex-info (str flag " cannot be combined with --json or --sarif") {::usage-error true}))))
  (when (:sarif opts)
    (when-not (= "check" cmd)
      (throw (ex-info "--sarif is supported by check" {::usage-error true})))
    (when (:json opts)
      (throw (ex-info "check accepts one of --json and --sarif" {::usage-error true}))))
  (when (and (:stdin opts) (not (#{"check" "type-at"} cmd)))
    (throw (ex-info "--stdin is supported by check and type-at" {::usage-error true})))
  (when (and (:require-sources opts) (not= "check" cmd))
    (throw (ex-info "--require-sources is supported by check" {::usage-error true})))
  (when (and (:require-complete-sources opts) (not= "check" cmd))
    (throw (ex-info "--require-complete-sources is supported by check" {::usage-error true})))
  (when (and (:audit-ignores opts) (not= "check" cmd))
    (throw (ex-info "--audit-ignores is supported by check" {::usage-error true})))
  (when (and (:config-file opts)
             (not (#{"check" "baseline" "coverage" "fix" "type-at" "contracts" "sig" "emit"} cmd)))
    (throw (ex-info (str cmd " does not accept --config") {::usage-error true})))
  (let [root (.getCanonicalPath (io/file (:root opts ".")))
        copts (select-keys opts [:strict :strict-nil :suppress-warnings :incremental :effects :config-file])]
    (case cmd
      "check" (let [status (check-cli root more opts copts System/in)]
                (shutdown-agents)
                (System/exit status))
      "watch" (let [watch-opts (session-opts copts)]
                (try
                  (watch/watch! (watch-targets root more) #(watch-check root more opts watch-opts))
                  (catch InterruptedException _ nil)
                  (finally (shutdown-agents))))
      "serve" (try
                (serve! root more copts)
                (finally (shutdown-agents)))
      "lsp" (let [status (try
                           (lsp! root more copts (contains? opts :root) System/in System/out)
                           (catch Exception e
                             (binding [*out* *err*] (println (or (ex-message e) "LSP connection failed")))
                             1)
                           (finally (shutdown-agents)))]
              (System/exit status))
      "baseline" (let [status (try
                                (prn (run-baseline root more copts))
                                0
                                (catch Exception e
                                  (when (::usage-error (ex-data e))
                                    (throw e))
                                  (binding [*out* *err*]
                                    (println "TSP840-04" (.getMessage e)))
                                  2))]
                   (shutdown-agents)
                   (System/exit status))
      "coverage" (let [report (run-coverage root more copts)]
                   (if (:json opts)
                     (println (json/write-str (coverage->json report)))
                     (print-coverage report (:coverage-trust opts)))
                   (shutdown-agents))
      "fix" (let [[id & paths] more
                  {:keys [status message] :as report}
                  (if id (run-fix root paths id (merge copts (select-keys opts [:apply? :sha256])))
                      {:version 1 :status :rejected :message "fix requires a diagnostic id"})]
              (if (:json opts)
                (println (json/write-str report))
                (println (name status) (or message (pr-str (dissoc report :version :status)))))
              (shutdown-agents)
              (System/exit (if (#{:preview :applied} status) 0 1)))
      "schema" (let [[action & paths] more
                     action ({"generate" :generate "verify" :verify} action)]
                 (when-not action
                   (println "usage: typespec schema generate|verify [paths] [--root dir] [--json]")
                   (System/exit 2))
                 (let [{:keys [artifact declarations losses diagnostics] :as report} (run-schema root paths action)]
                   (if (:json opts)
                     (println (json/write-str (update report :diagnostics #(mapv diag->json %))))
                     (if (seq diagnostics)
                       (run! #(println (format-diag %)) diagnostics)
                       (println (str artifact ": " declarations " declaration(s), " (count losses) " recorded loss(es)"))))
                   (shutdown-agents)
                   (System/exit (if (seq diagnostics) 1 0))))
      "sig" (let [res (run-check root nil copts)]
              (run! println (sig-lines res (symbol (first more)))))
      "emit" (let [[namespace & paths] more
                   result (if (seq namespace)
                            (run-emit root paths (symbol namespace) copts)
                            {:diagnostics [(externs/diagnostic "typespec.edn" "TSP710-04" "emit requires a namespace")]})]
               (if-let [bundle (:bundle result)]
                 (binding [*print-length* nil *print-level* nil *print-meta* false] (prn bundle))
                 (binding [*out* *err*]
                   (run! #(println (format-diag %)) (:diagnostics result))))
               (shutdown-agents)
               (System/exit (if (:bundle result) 0 1)))
      "contracts" (let [res (run-check root more (assoc copts :track-uses true))
                        ds (:diagnostics res)
                        out (merge {:version 1 :contracts (:contracts res) :diagnostics ds}
                                   (select-keys res [:suppressed-warnings]))]
                    (if (:json opts)
                      (println (json/write-str (assoc out :diagnostics (mapv diag->json ds))))
                      (prn out))
                    (shutdown-agents)
                    (System/exit (if (some #(= :error (:severity %)) ds) 1 0)))
      "contracts-diff" (let [[base-root & paths] more
                             status (contracts-diff-cli base-root root paths opts)]
                         (shutdown-agents)
                         (System/exit status))
      "type-at" (type-at-cli root more opts copts)
      (throw (ex-info (str "unknown command " cmd) {::usage-error true})))))

(defn- print-usage []
  (println "usage: typespec check [paths] [--json|--sarif|--summary] [--extended-diagnostics] [--slow-forms N] [--errors-only] [--source-kind source|test] [--code CODE] [--reason REASON] [--origin ORIGIN] [--focus PATH] [--related FILE:LINE:COLUMN] [--require-sources] [--require-complete-sources] [--strict] [--strict-nil] [--incremental|--no-incremental] [--effects] [--root dir] [--config file] [--show-suppressed-warnings] [--audit-ignores]")
  (println "       typespec check <file.clj|file.cljc> [paths] --stdin [--json|--sarif|--summary] [--extended-diagnostics] [--slow-forms N] [--errors-only] [--source-kind source|test] [--code CODE] [--reason REASON] [--origin ORIGIN] [--focus PATH] [--related FILE:LINE:COLUMN] [--root dir]")
  (println "       typespec watch [paths] [--json] [--incremental|--no-incremental] [--root dir]")
  (println "       typespec serve [paths] [--incremental|--no-incremental] [--root dir]")
  (println "       typespec lsp [paths] [--root dir]")
  (println "       typespec baseline [paths] [--root dir] > baseline.edn")
  (println "       typespec coverage [paths] [--json] [--trust] [--root dir]")
  (println "       typespec schema generate|verify [paths] [--root dir] [--json]")
  (println "       typespec contracts [paths] [--json] [--root dir]")
  (println "       typespec contracts-diff <baseline-root> [paths] [--json] [--root current-root]")
  (println "       typespec emit <ns> [paths] [--root dir]")
  (println "       typespec fix <id> [paths] [--sha256 HEX] [--apply] [--json] [--root dir]")
  (println "       typespec sig <ns> [--root dir]")
  (println "       typespec type-at <file>:<line>:<col> [paths] [--stdin] [--json] [--root dir]"))

(defn -main [& args]
  (try
    (let [[opts [cmd & more]] (parse-args args)]
      (if (or (:help opts) (nil? cmd) (= "help" cmd))
        (print-usage)
        (dispatch-command opts cmd more)))
    (catch clojure.lang.ExceptionInfo e
      (if (::usage-error (ex-data e))
        (do
          (if (some #{"--json"} (take-while #(not= "--" %) args))
            (println (json/write-str {:version 1 :error (ex-message e)}))
            (binding [*out* *err*]
              (println (ex-message e))
              (println "Run typespec --help for usage.")))
          (shutdown-agents)
          (System/exit 2))
        (throw e)))))
