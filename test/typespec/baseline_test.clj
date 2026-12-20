(ns typespec.baseline-test
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [typespec.baseline :as baseline]
            [typespec.check :as check]
            [typespec.edits :as edits]
            [typespec.incremental :as incremental]
            [typespec.main :as main]
            [typespec.parse :as parse]))

(defn- write-file [root path contents]
  (let [file (io/file root path)]
    (io/make-parents file)
    (spit file contents)))

(defn- with-baseline [source test-project]
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-baseline" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (try
      (write-file root "src/api.clj" source)
      (write-file root "typespec.edn" "{:baseline \"baseline.edn\"}")
      (let [snapshot (main/run-baseline (str root) nil {})]
        (write-file root "baseline.edn" (pr-str snapshot))
        (test-project root snapshot #(main/run-check (str root) nil %)))
      (finally
        (doseq [file (reverse (file-seq root))]
          (io/delete-file file))))))

(deftest stable-edn-overrides-ambient-print-options
  (let [data (with-meta {:contract/arguments [1 2 3] :contract/return [4 5 6]} {:contract/source :written})
        limited (fn [include-meta?]
                  (binding [*print-length* 1 *print-level* 1 *print-meta* (not include-meta?)
                            *print-readably* false *print-dup* true *print-namespace-maps* false]
                    (baseline/edn-string data include-meta?)))]
    (is (= (baseline/edn-string data) (limited false)))
    (is (= (baseline/edn-string data true) (limited true)))
    (is (= (meta data) (meta (edn/read-string (limited true)))))))

(deftest checker-version-covers-analysis-sources
  ;; Classify new namespaces explicitly so that a source-only change cannot
  ;; silently reuse obsolete diagnostics in an incremental check.
  (let [presentation #{"key_completion.clj" "lsp.clj" "sarif.clj" "signature_help.clj" "timings.clj" "watch.clj"}
        root (io/file "src/typespec")
        sources (->> (file-seq root)
                     (filter #(.isFile %))
                     (map #(str/replace (str (.relativize (.toPath root) (.toPath %))) "\\" "/"))
                     (filter #(str/ends-with? % ".clj"))
                     (remove presentation))]
    (is (= (sort (conj sources "stdlib-metadata.edn")) @#'baseline/checker-resources)))
  (let [version (fn [changed]
                  (with-redefs [baseline/checker-resource-fingerprint #(if (= % changed) "changed" "original")]
                    (#'baseline/compute-checker-version)))
        original (version nil)]
    (is (= original (version "lsp.clj")))
    (doseq [resource ["check/infer/arithmetic.clj" "check/return_waits.clj"
                      "regex.clj" "syntax.clj" "java_bytecode.clj" "java_generics.clj"]]
      (is (not= original (version resource)) resource))))

(deftest checker-version-distinguishes-resource-bytes
  (let [path (java.nio.file.Files/createTempFile "typespec-checker-resource" ".clj"
                                                  (make-array java.nio.file.attribute.FileAttribute 0))
        replacement (atom (.toURL (.toUri path)))
        resource io/resource
        version @#'baseline/compute-checker-version
        write! (fn [value]
                 (java.nio.file.Files/write path (byte-array [(unchecked-byte value)])
                                            (make-array java.nio.file.OpenOption 0)))]
    (try
      (with-redefs [io/resource (fn [name]
                                  (if (= "typespec/check.clj" name) @replacement (resource name)))]
        (write! 0xFF)
        (let [before (version)]
          (is (= before (version)))
          (write! 0xFE)
          (let [changed (version)]
            (is (not= before changed))
            (reset! replacement nil)
            (is (not= changed (version))))))
      (finally (java.nio.file.Files/deleteIfExists path)))))

(deftest module-prefetch-is-cancelled-when-source-preparation-fails
  (let [started (promise)
        release (promise)
        interrupted (promise)
        parse-error (ex-info "reader error" {})]
    (try
      (with-redefs-fn {#'incremental/module-to-prefetch (constantly ["java-home" :modules])
                       #'incremental/file-digest (fn [file]
                                                   (deliver started file)
                                                   (try @release
                                                        (catch InterruptedException _
                                                          (deliver interrupted true))))}
        (fn []
          (let [error (try
                        (incremental/with-module-fingerprint
                         true (fn [_]
                                (is (= :modules (deref started 5000 nil)))
                                (throw parse-error)))
                        (catch Exception e e))]
            (is (identical? parse-error error)))
          (is (true? (deref interrupted 5000 false)))))
      (finally (deliver release nil)))))

(deftest incremental-session-reuses-file-dependency-scans
  (let [snapshot (fn [file text]
                   {:file file :hash (edits/text-sha text) :source (parse/parse-string file text)})
        provider (snapshot "src/provider.clj" "(ns provider (:require [clojure.spec.alpha :as s])) (defn value [] 1)")
        client (snapshot "src/client.clj" "(ns client (:require [provider :as p])) (p/value)")
        unrelated (snapshot "src/other.clj" "(ns other) :catalog/token")
        edited (snapshot (:file provider) "(ns provider (:require [clojure.spec.alpha :as s])) (defn value [] 2)")
        expanded (snapshot (:file provider) "(ns provider (:require [clojure.spec.alpha :as s])) (s/def :catalog/token int?)")
        dynamic (snapshot (:file provider) "(ns provider) (eval '(def altered 1))")
        cache (atom nil)
        visited (atom [])
        scan @#'incremental/reduce-syntax
        keys-for (fn [snapshots opts]
                   (let [expected (#'incremental/dependency-keys snapshots opts)
                         actual (with-redefs-fn {#'incremental/reduce-syntax
                                                   (fn [f initial file]
                                                     (swap! visited conj (:file file))
                                                     (scan f initial file))}
                                  #(#'incremental/dependency-keys snapshots opts cache))]
                     (is (= expected actual))
                     actual))]
    (keys-for [provider client unrelated] {})
    (reset! visited [])
    (keys-for [edited client unrelated] {})
    (is (= (repeat 2 (:file provider)) @visited))
    (reset! visited [])
    (let [expanded-keys (keys-for [expanded client unrelated] {})]
      (is (= (get expanded-keys (:file provider)) (get expanded-keys (:file unrelated)))))
    (is (some #{(:file unrelated)} @visited))
    (is (= 1 (count (set (vals (keys-for [dynamic client unrelated] {}))))))
    (keys-for [edited unrelated] {})
    (keys-for [edited unrelated] {:externs ["contracts.edn"]})
    (keys-for [provider client unrelated] {})))

(deftest incremental-check-reuses-independent-components-and-preserves-diagnostics
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-incremental" (make-array java.nio.file.attribute.FileAttribute 0)))
        opts {::check/diagnostics-only true :incremental true :audit-ignores true ::main/decoded-cache (atom nil)}
        run #(main/run-check (str root) nil %)
        checked #(select-keys % [:diagnostics :trust :ignore-audit])]
    (try
      (write-file root "src/api.clj" "(ns api)\n(defn accept {:t/sig '[string? :-> string?]} [x] x)")
      (write-file root "src/client.clj" "(ns client (:require [api :as a]))\n(a/accept 42)")
      (write-file root "src/other.clj" "(ns other)
(inc #_(t/any) \"legacy\")
#_(t/ignore TSP2345 \"fixture\") (inc \"bad\")")
      ;; Reading this many entries back changes the EDN map's representation.
      (dotimes [i 9]
        (write-file root (str "src/unrelated" i ".clj") (str "(ns unrelated" i ")\n(inc 1)")))
      (let [cold (binding [*print-length* 2 *print-level* 2] (run opts))
            warm (with-redefs-fn {#'incremental/dependency-keys
                                   (fn [& _] (throw (ex-info "rebuilt dependencies for unchanged sources" {})))}
                   #(run opts))
            same-session (with-redefs-fn {#'incremental/decode-cache-section
                                          (fn [& _] (throw (AssertionError. "decoded an unchanged cache")))}
                           #(run opts))]
        (is (= {:checked 12 :reused 0} (:incremental cold)))
        (is (= {:checked 0 :reused 12} (:incremental warm) (:incremental same-session)))
        (is (= (checked cold) (checked warm) (checked same-session)))
        (is (= ["TSP2345"] (mapv :code (:diagnostics warm))))
        (is (= {:any 1 :cast 0 :ignore 1} (:trust warm))))
      ;; Even a change that leaves the EDN readable invalidates the stored checksum.
      (spit (io/file root ".typespec/check-cache.edn") "\n" :append true)
      (is (= {:checked 12 :reused 0} (:incremental (run opts))))
      (write-file root "src/api.clj" "(ns api)\n(defn accept {:t/sig '[int? :-> int?]} [x] x)")
      (let [changed (run opts)
            full (run (dissoc opts :incremental))]
        (is (= {:checked 2 :reused 10} (:incremental changed)))
        (is (= (checked full) (checked changed)))
        (is (empty? (:diagnostics changed))))
      (write-file root "src/client.clj" "(ns client)\n(inc 42)")
      (let [changed (run opts)
            full (run (dissoc opts :incremental))]
        (is (= {:checked 2 :reused 10} (:incremental changed)))
        (is (= (checked full) (checked changed))))
      (write-file root ".typespec/check-cache.edn" "{:damaged")
      (is (= {:checked 12 :reused 0} (:incremental (run opts))))
      (write-file root "src/client.clj" "(ns client (:require [api :as a] [external :as e]))\n(e/parse 42)")
      (let [external (assoc opts :externs ["external.edn"])]
        (write-file root "external.edn" "{external/parse [string? :-> string?]}")
        (is (= ["TSP2345"] (mapv :code (:diagnostics (run external)))))
        (write-file root "external.edn" "{external/parse [int? :-> int?]}")
        (let [changed (run external)
              full (run (dissoc external :incremental))]
          (is (= {:checked 12 :reused 0} (:incremental changed)))
          (is (= (checked full) (checked changed)))
          (is (empty? (:diagnostics changed)))))
      (finally
        (doseq [file (reverse (file-seq root))]
          (io/delete-file file true))))))

(deftest incremental-check-refreshes-nested-spec-guards
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-spec-guards" (make-array java.nio.file.attribute.FileAttribute 0)))
        run #(main/run-check (str root) nil {::check/diagnostics-only true :incremental %})
        define! #(write-file root "src/api.clj"
                             (str "(ns api (:require [clojure.spec.alpha :as s]))
                                   (s/def ::n " % ")
                                   (s/def ::row (s/keys :req-un [::n]))
                                   (s/def ::rows (s/coll-of ::row :kind vector?))
                                   (defn rows? [x] (s/valid? ::rows x))"))]
    (try
      (define! "int?")
      (write-file root "src/client.clj"
                  "(ns client (:require [api :as api]))
                   (inc (:n (ffirst (filter api/rows? [[{:n 1}] [{:n \"a\"}]]))))")
      (let [cold (run true)
            warm (run true)]
        (is (empty? (:diagnostics cold)) (pr-str (:diagnostics cold)))
        (is (= (:diagnostics cold) (:diagnostics warm)))
        (is (= {:checked 0 :reused 2} (:incremental warm))))
      (define! "string?")
      (let [changed (run true)]
        (is (= ["TSP2345"] (mapv :code (:diagnostics changed))))
        (is (= (:diagnostics (run false)) (:diagnostics changed))))
      (finally
        (doseq [file (reverse (file-seq root))]
          (io/delete-file file true))))))

(deftest check-flags-override-project-incremental-configuration
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-incremental-flag" (make-array java.nio.file.attribute.FileAttribute 0)))
        run (fn [& flags]
              (let [[opts [_ & paths]] (#'main/parse-args (into ["check"] flags))]
                (main/run-check root paths (assoc opts ::check/diagnostics-only true))))]
    (try
      (write-file root "typespec.edn" "{:incremental true}")
      (write-file root "src/api.clj" "(ns api)\n(inc 1)")
      (let [cold (run)
            disabled (run "--incremental" "--no-incremental")
            reenabled (run "--no-incremental" "--incremental")]
        (is (= {:checked 1 :reused 0} (:incremental cold)))
        (is (nil? (:incremental disabled)))
        (is (= {:checked 0 :reused 1} (:incremental reenabled)))
        (is (apply = (map :diagnostics [cold disabled reenabled]))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest cli-incremental-check-reuses-only-an-exact-report
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-incremental-report" (make-array java.nio.file.attribute.FileAttribute 0)))
        provider "(ns api)\n(defn accept [x] x)"
        source "(ns client (:require [api :as a]))
(a/accept 42)
(defn label [f] (when (instance? java.io.File f) (do \"unused\" (.getName f))))
#_(t/ignore TSP2345 \"fixture\") (inc \"bad\")"
        run (fn [opts]
              (let [exit (volatile! nil)
                    output (with-out-str
                             (vreset! exit (#'main/check-cli root [] {:json true} opts nil)))]
                [@exit (json/read-str output :key-fn keyword)]))
        comparable (fn [[exit report]] [exit (dissoc report :incremental)])
        parse-source parse/parse-string
        no-source-parse (fn [file text]
                          (when (str/ends-with? file ".clj")
                            (throw (ex-info "parsed an unchanged source" {:file file})))
                          (parse-source file text))
        no-check (fn [& _] (throw (ex-info "checked unchanged sources" {})))]
    (try
      (write-file root "typespec.edn" "{:incremental true :audit-ignores true}")
      (write-file root "src/api.clj" provider)
      (write-file root "src/client.clj" source)
      (write-file root "src/api.types.edn" "{api/accept [string? :-> string?]}")
      (testing "an unchanged CLI check preserves fixes, trust, and the exit code"
        (let [[exit report :as cold] (run {})
              warm (with-redefs [parse/parse-string no-source-parse check/check-files no-check] (run {}))]
          (is (= 1 exit))
          (is (= {:checked 2 :reused 0} (:incremental report)))
          (is (= {:checked 0 :reused 2} (:incremental (second warm))))
          (is (= (comparable cold) (comparable warm) (comparable (run {:incremental false}))))
          (is (= (edits/text-sha source) (:file_sha (first (filter :fixes (:diagnostics report))))))
          (is (= 1 (get-in report [:trust :ignore])))))
      (testing "sidecar or configuration changes invalidate the report"
        (write-file root "src/api.types.edn" "{api/accept [int? :-> int?]}")
        (let [[exit report :as changed] (run {})]
          (is (= 0 exit))
          (is (= {:checked 2 :reused 0} (:incremental report)))
          (is (= (comparable changed) (comparable (run {:incremental false})))))
        (let [strict (run {:strict true})]
          (is (= {:checked 2 :reused 0} (:incremental (second strict))))
          (is (= (comparable strict) (comparable (run {:strict true :incremental false}))))))
      (testing "an incomplete source never returns a stale report or replaces the cache"
        (let [_ (run {})
              cache (io/file root ".typespec/check-cache.edn")
              before (slurp cache)]
          (write-file root "src/client.clj" (str source "\n("))
          (let [[exit report] (run {})]
            (is (= 1 exit))
            (is (some #(= "TSP9005" (:code %)) (:diagnostics report)))
            (is (nil? (:incremental report)))
            (is (= before (slurp cache))))
          (write-file root "src/client.clj" source)
          (is (= {:checked 0 :reused 2}
                 (:incremental (second (with-redefs [parse/parse-string no-source-parse] (run {}))))))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest incremental-report-and-body-decode-only-the-needed-sections
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-cache-sections" (make-array java.nio.file.attribute.FileAttribute 0)))
        run (fn []
              (json/read-str (with-out-str (#'main/check-cli root [] {:json true} {:incremental true} nil))
                             :key-fn keyword))
        decode @#'incremental/decode-cache-section
        without-section (fn [prefix]
                          (with-redefs-fn
                            {#'incremental/decode-cache-section
                             (fn [^bytes bytes offset length]
                               (when (str/starts-with? (String. bytes (int offset) (int length) "UTF-8") prefix)
                                 (throw (AssertionError. (str "read unused cache section " prefix))))
                               (decode bytes offset length))}
                            run))]
    (try
      (write-file root "src/api.clj" "(ns api)\n(inc :bad)")
      (write-file root "src/independent.clj" "(ns independent)\n(inc 1)")
      (let [cold (run)
            warm (without-section "{:entries")]
        (is (= {:checked 0 :reused 2} (:incremental warm)))
        (is (= (dissoc cold :incremental) (dissoc warm :incremental))))
      (write-file root "src/api.clj" "(ns api)\n(inc 1)")
      (let [edited (without-section "{:diagnostics")]
        (is (= {:checked 1 :reused 1} (:incremental edited)))
        (is (empty? (:diagnostics edited))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest cli-report-cache-hashes-source-bytes-before-decoding
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-report-source-bytes" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (io/file root "src/api.clj")
        prefix "(ns api)\n;; "
        valid-source (str prefix \uFFFD)
        run (fn []
              (json/read-str (with-out-str (#'main/check-cli root [] {:json true} {:incremental true} nil))
                             :key-fn keyword))
        warm (fn []
               (with-redefs [edits/source-snapshot
                             (fn [& _] (throw (ex-info "decoded unchanged source bytes" {})))]
                 (:incremental (run))))]
    (try
      (io/make-parents file)
      (spit file valid-source :encoding "UTF-8")
      (let [before (edits/read-source file)]
        (is (= {:checked 1 :reused 0} (:incremental (run))))
        (is (= {:checked 0 :reused 1} (warm)))
        (spit file prefix :encoding "UTF-8")
        (with-open [out (io/output-stream file :append true)]
          (.write ^java.io.OutputStream out (int 0xFF)))
        (let [after (edits/read-source file)]
          (is (= (:text before) (:text after)))
          (is (not= (:sha256 before) (:sha256 after)))
          (let [report (run)]
            (is (= ["TSP9006"] (mapv :code (:diagnostics report))))
            (is (nil? (:incremental report)))))
        (spit file valid-source :encoding "UTF-8")
        (is (= {:checked 0 :reused 1} (warm))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest a-reader-error-keeps-other-diagnostics-and-preserves-the-cache
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-reader-errors" (make-array java.nio.file.attribute.FileAttribute 0)))
        opts {::check/diagnostics-only true ::main/capture-sources true :incremental true}
        run #(main/run-check root nil opts)
        cache (io/file root ".typespec/check-cache.edn")
        broken "(ns broken)\n(inc"
        repaired "(ns broken)\n(inc 1)"]
    (try
      (write-file root "src/broken.clj" broken)
      (write-file root "src/valid.clj" "(ns valid)\n(inc \"bad\")")
      (let [{:keys [diagnostics files incremental]} (run)]
        (is (= 2 files))
        (is (nil? incremental))
        (is (= [["src/broken.clj" "TSP9005"] ["src/valid.clj" "TSP2345"]]
               (mapv (juxt :file :code) diagnostics)))
        (is (= {:row 2 :col 5 :end-row 2 :end-col 5} (:pos (first diagnostics))))
        (is (not (.exists cache))))
      (is (thrown? clojure.lang.ExceptionInfo (main/run-baseline root nil {})))
      (write-file root "src/broken.clj" repaired)
      (is (= {:checked 2 :reused 0} (:incremental (run))))
      (write-file root "baseline.edn" (pr-str (main/run-baseline root nil {})))
      (let [saved (slurp cache)]
        (write-file root "src/broken.clj" broken)
        (is (nil? (:incremental (run))))
        (let [compared (main/run-check root nil (assoc opts :baseline "baseline.edn"))]
          (is (= ["TSP9005" "TSP2345"] (mapv :code (:diagnostics compared))))
          (is (= :incompatible (get-in compared [:baseline :status]))))
        (is (= saved (slurp cache))))
      (write-file root "src/broken.clj" repaired)
      (is (= {:checked 0 :reused 2} (:incremental (run))))
      (is (= :passed (get-in (main/run-check root nil (assoc opts :baseline "baseline.edn")) [:baseline :status])))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest unreadable-source-keeps-other-diagnostics-and-preserves-the-cache
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-unreadable-source" (make-array java.nio.file.attribute.FileAttribute 0)))
        opts {::check/diagnostics-only true ::main/capture-sources true :incremental true}
        file (str (io/file root "src/disappeared.clj"))
        cache (io/file root ".typespec/check-cache.edn")
        read-source edits/read-source
        run #(main/run-check root nil opts)]
    (try
      (write-file root "src/disappeared.clj" "(ns disappeared)\n(inc 1)")
      (write-file root "src/valid.clj" "(ns valid)\n(inc :x)")
      (is (= {:checked 2 :reused 0} (:incremental (run))))
      (let [saved (slurp cache)]
        (with-redefs [edits/read-source (fn [path]
                                         (if (= file (str path))
                                           (throw (java.nio.file.NoSuchFileException. file))
                                           (read-source path)))]
          (let [{:keys [diagnostics files incremental] :as partial} (run)]
            (is (= 2 files))
            (is (= [["src/disappeared.clj" "TSP9006"] ["src/valid.clj" "TSP2345"]]
                   (mapv (juxt :file :code) diagnostics)))
            (is (= #{:unreadable-file} (:reasons (first diagnostics))))
            (is (= #{"src/valid.clj"} (set (keys (::main/source-inputs partial)))))
            (is (nil? incremental)))
          (is (thrown? java.nio.file.NoSuchFileException (main/run-baseline root nil opts))))
        (is (= saved (slurp cache)))
        (is (= {:checked 0 :reused 2} (:incremental (run)))))
      (finally (doseq [entry (reverse (file-seq root))] (io/delete-file entry true))))))

(deftest incremental-check-detects-byte-changes-that-decode-to-the-same-text
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-incremental-utf8" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (io/file root "src/api.clj")
        path (.toPath file)
        prefix "(ns api)\n(inc 1)\n;; "
        opts {::check/diagnostics-only true ::main/capture-sources true :incremental true}
        run #(main/run-check root nil opts)
        input #(get-in % [::main/source-inputs "src/api.clj"])
        write-invalid! (fn [invalid-byte]
                         (with-open [output (io/output-stream file)]
                           (.write output (.getBytes prefix java.nio.charset.StandardCharsets/UTF_8))
                           (.write output (int invalid-byte))))]
    (try
      (io/make-parents file)
      (spit file (str prefix \uFFFD) :encoding "UTF-8")
      (let [valid (run)]
        (write-invalid! 0xFF)
        (let [invalid (run)
              original-time (java.nio.file.Files/getLastModifiedTime path (make-array java.nio.file.LinkOption 0))]
          (write-invalid! 0xFE)
          (java.nio.file.Files/setLastModifiedTime path original-time)
          (let [changed (run)
                checks [valid invalid changed]
                inputs (mapv input checks)]
            (is (every? #(= {:checked 1 :reused 0} (:incremental %)) checks))
            (is (every? #(empty? (:diagnostics %)) checks))
            (is (apply = (map :text inputs)))
            (is (= [true false false] (mapv :lossless? inputs)))
            (is (= 3 (count (distinct (map :sha256 inputs))))))))
      (finally (doseq [f (reverse (file-seq root))] (io/delete-file f true))))))

(deftest incremental-check-follows-specs-registered-in-another-namespace
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-incremental-specs" (make-array java.nio.file.attribute.FileAttribute 0)))
        opts {::check/diagnostics-only true :incremental true}
        run #(main/run-check root nil %)
        register (fn [pred]
                   (write-file root "src/registry.clj"
                               (str "(ns registry (:require [clojure.spec.alpha :as s]))\n"
                                    "(s/def :shared/label " pred ")")))]
    (try
      (register "string?")
      (write-file root "src/consumer.clj"
                  "(ns consumer)\n(defn label {:t/sig '[:-> :shared/label]} [] 42)")
      (write-file root "src/directive.clj" "(ns directive)\n(inc #_(t/cast :shared/label) 42)")
      (write-file root "src/unrelated.clj" "(ns unrelated)\n(inc 1)")
      (let [cold (run opts)]
        (is (= {:checked 4 :reused 0} (:incremental cold)))
        (is (= ["src/consumer.clj" "src/directive.clj"] (mapv :file (:diagnostics cold)))))
      (register "int?")
      (let [changed (run opts)]
        (is (= {:checked 3 :reused 1} (:incremental changed)))
        (is (= (:diagnostics (run (dissoc opts :incremental))) (:diagnostics changed)))
        (is (empty? (:diagnostics changed))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest incremental-check-follows-wildcard-prefix-requires
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-incremental-wildcard" (make-array java.nio.file.attribute.FileAttribute 0)))
        opts {::check/diagnostics-only true :incremental true}
        provider (fn [pred]
                   (write-file root "src/library/tool.clj"
                               (str "(ns library.tool)\n(defn run {:t/sig '[" pred " :-> " pred "]} [x] x)")))
        check #(main/run-check root nil opts)]
    (try
      (provider "string?")
      (write-file root "src/client.clj" "(ns client (:require (library [tool :refer :all])))\n(run 42)")
      (write-file root "src/independent.clj" "(ns independent)\n(inc 0)")
      (is (= ["TSP2345"] (mapv :code (:diagnostics (check)))))
      (provider "int?")
      (let [changed (check)]
        (is (= {:checked 2 :reused 1} (:incremental changed)))
        (is (empty? (:diagnostics changed))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest incremental-check-uses-literal-prelude-dependency-edges
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-incremental-prelude" (make-array java.nio.file.attribute.FileAttribute 0)))
        opts {::check/diagnostics-only true :incremental true}
        run #(main/run-check root nil %)
        provider (fn [pred]
                   (write-file root "src/provider.clj"
                               (str "(ns provider)\n(defn accept {:t/sig '[" pred " :-> " pred "]} [x] x)")))]
    (try
      (provider "string?")
      (write-file root "src/client.clj" "(ns client)\n(require 'provider)\n(alias 'p 'provider)\n(p/accept 42)")
      (write-file root "src/loader.clj" "(ns loader)\n(require 'provider)\n(inc 1)")
      (write-file root "src/unrelated.clj" "(ns unrelated)\n(inc 1)")
      (is (= ["TSP2345"] (mapv :code (:diagnostics (run opts)))))
      (provider "int?")
      (let [changed (run opts)]
        (is (= {:checked 3 :reused 1} (:incremental changed)))
        (is (empty? (:diagnostics changed)))
        (is (= (:diagnostics (run (dissoc opts :incremental))) (:diagnostics changed))))
      (write-file root "src/unrelated.clj" "(ns unrelated)\n(inc 1)\n(require 'provider)")
      (provider "string?")
      (let [changed (run opts)]
        (is (= {:checked 4 :reused 0} (:incremental changed)))
        (is (= ["TSP2345"] (mapv :code (:diagnostics changed)))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest incremental-check-follows-automatic-sidecar-references
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-incremental-sidecar" (make-array java.nio.file.attribute.FileAttribute 0)))
        opts {::check/diagnostics-only true :incremental true}
        run #(main/run-check root nil %)
        register (fn [pred]
                   (write-file root "src/registry.clj"
                               (str "(ns registry (:require [clojure.spec.alpha :as s]))\n"
                                    "(s/def ::label " pred ")")))]
    (try
      (register "string?")
      (write-file root "src/api.clj" "(ns api)\n(defn label [x] x)")
      (write-file root "src/api.types.edn" "{api/label [:registry/label :-> :registry/label]}")
      (write-file root "src/client.clj" "(ns client (:require [api :as a]))\n(a/label \"draft\")")
      (is (empty? (:diagnostics (run opts))))
      (is (= {:checked 0 :reused 3} (:incremental (run opts))))
      (register "int?")
      (let [changed (run opts)
            full (run (dissoc opts :incremental))
            warm (run opts)]
        (is (= {:checked 3 :reused 0} (:incremental changed)))
        (is (= {:checked 0 :reused 3} (:incremental warm)))
        (is (= (:diagnostics full) (:diagnostics changed) (:diagnostics warm)))
        (is (= [["src/client.clj" "TSP2345"]] (mapv (juxt :file :code) (:diagnostics changed)))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest incremental-callers-use-the-current-inferred-position
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "typespec-index" (make-array java.nio.file.attribute.FileAttribute 0)))
        run #(main/run-check root nil {::check/diagnostics-only true :incremental %})
        provider #(write-file root "src/api.clj" (str "(ns api)\n(defn pick [xs] (nth xs " % " 0))"))
        client #(write-file root "src/client.clj"
                            (str "(ns client (:require [api :as a]))\n(inc (a/pick " % "))"))]
    (try
      (write-file root "src/other.clj" "(ns other)\n(inc 1)")
      (provider 0)
      (client "[1 :bad]")
      (is (empty? (:diagnostics (run true))))
      ;; The arity stays the same. Editing either end invalidates the
      ;; connected pair while the independent namespace remains reusable.
      (doseq [[edit codes] [[#(provider 1) ["TSP2345"]]
                            [#(client "[1]") []]
                            [#(client "[1 nil]") ["TSP2531"]]
                            [#(provider 0) []]]]
        (edit)
        (let [changed (run true)
              warm (run true)
              full (run false)]
          (is (= {:checked 2 :reused 1} (:incremental changed)))
          (is (= {:checked 0 :reused 3} (:incremental warm)))
          (is (= codes (mapv :code (:diagnostics changed))))
          (is (= (:diagnostics changed) (:diagnostics warm) (:diagnostics full)))))
      (finally
        (doseq [file (reverse (file-seq root))]
          (io/delete-file file true))))))

(deftest incremental-guard-validation-depends-on-the-project-snapshot
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-incremental-guards" (make-array java.nio.file.attribute.FileAttribute 0)))
        opts {::check/diagnostics-only true :incremental true}
        run #(main/run-check root nil %)
        provider (io/file root "src/provider.clj")
        calls (atom [])
        validate-guard @#'check/guard-body-valid?]
    (try
      (write-file root "src/provider.clj" "(ns provider)\n(defn accepts {:t/sig '[int? :-> int?]} [x] x)")
      (write-file root "src/consumer.clj"
                  "(ns consumer (:require [provider :as p]))
                   (defn text? {:t/guard '{:type string? :mode :checked}} [x]
                     (p/accepts 1)
                     (string? x))")
      (with-redefs-fn {#'check/guard-body-valid?
                       (fn [ctx definition options summaries]
                         (swap! calls conj (get-in ctx [:file :ns]))
                         (validate-guard ctx definition options summaries))}
        (fn []
          (let [cold (run opts)
                cache-path (.toPath (io/file root ".typespec/check-cache.edn"))
                old-time (java.nio.file.attribute.FileTime/fromMillis 1000000000)]
            (is (empty? (:diagnostics cold)))
            (is (some #{'consumer} @calls))
            (java.nio.file.Files/setLastModifiedTime cache-path old-time)
            (reset! calls [])
            (is (= (:diagnostics cold) (:diagnostics (run opts))))
            (is (empty? @calls))
            (is (= old-time (java.nio.file.Files/getLastModifiedTime
                              cache-path (make-array java.nio.file.LinkOption 0)))))
          (let [path (.toPath provider)
                original-time (java.nio.file.Files/getLastModifiedTime path (make-array java.nio.file.LinkOption 0))]
            (spit provider "(ns provider)\n(defn accepts {:t/sig '[map? :-> map?]} [x] x)")
            (java.nio.file.Files/setLastModifiedTime path original-time))
          (let [changed (run opts)]
            (is (some #{'consumer} @calls))
            (is (some #(= "TSP250-03" (:code %)) (:diagnostics changed)))
            (is (= (:diagnostics (run (dissoc opts :incremental))) (:diagnostics changed)))
            (reset! calls [])
            (is (= (:diagnostics changed) (:diagnostics (run opts))))
            (is (empty? @calls)))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest generic-externs-have-stable-cache-and-baseline-fingerprints
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                      "typespec-generic-cache" (make-array java.nio.file.attribute.FileAttribute 0)))
        opts {::check/diagnostics-only true :incremental true}
        run #(main/run-check root nil %)]
    (try
      (write-file root "src/client.clj" "(ns client (:require [external :as e]))\n(e/numeric \"wrong\")")
      (write-file root "typespec.edn" "{:externs [\"external.edn\"]}")
      (write-file root "external.edn" "{external/numeric (t/all [(a :< number?)] [a :-> a])}")
      (let [cold (binding [*print-length* 1 *print-level* 2 *print-namespace-maps* false] (run opts))
            warm (run opts)
            snapshot (main/run-baseline root nil {})]
        (is (= {:checked 1 :reused 0} (:incremental cold)))
        (is (= {:checked 0 :reused 1} (:incremental warm)))
        (is (= (:diagnostics cold) (:diagnostics warm)))
        (is (re-find #"generic bound a" (get-in warm [:diagnostics 0 :message])))
        (write-file root "baseline.edn" (pr-str snapshot))
        (is (= :passed (get-in (run (assoc opts :baseline "baseline.edn")) [:baseline :status]))))
      (write-file root "external.edn" "{external/numeric (t/all [(value :< number?)] [value :-> value])}")
      (let [fresh (run opts)]
        (is (= {:checked 1 :reused 0} (:incremental fresh)))
        (is (re-find #"generic bound value" (get-in fresh [:diagnostics 0 :message]))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest matches-known-errors-through-whitespace-and-keeps-multiplicity
  (with-baseline "(ns api)\n(inc \"bad\")"
    (fn [root snapshot check]
      (write-file root "src/api.clj" "(ns api)\n\n  (inc\n    \"bad\")")
      (let [{:keys [baseline diagnostics]} (check {})]
        (is (= [:passed 1] ((juxt :status :known-errors) baseline)))
        (is (= ["TSP2345"] (mapv :code diagnostics)))
        (is (= 4 (get-in diagnostics [0 :pos :row]))))
      (write-file root "src/api.clj" "(ns api)\n(inc \"bad\")\n(inc \"bad\")")
      (let [baseline (:baseline (check {}))]
        (is (= [:failed 1] ((juxt :status :known-errors) baseline)))
        (is (= [["src/api.clj" 3]] (mapv (juxt :file (comp :row :pos)) (:new-errors baseline)))))
      (write-file root "src/api.clj" "(ns api)\n(inc 42)")
      (write-file root "src/nested/api.clj" "(ns nested.api)\n(inc \"bad\")")
      (let [baseline (:baseline (check {}))]
        (is (= ["src/nested/api.clj"] (mapv :file (:new-errors baseline))))
        (is (= ["src/api.clj"] (mapv :file (:resolved-errors baseline)))))
      (write-file root "src/nested/api.clj" "(ns nested.api)\n(inc 42)")
      (is (= :passed (get-in (check {}) [:baseline :status])))
      (is (= (pr-str snapshot) (slurp (io/file root "baseline.edn")))))))

(deftest tracks-new-and-moved-trust-sites-independently
  (with-baseline "(ns api)
#_(t/ignore TSP2345 \"legacy\") (inc \"wrong\")
(defn display [] (inc #_(t/any \"migration\") \"bad\"))
(defn render [] (inc 1))"
    (fn [root _ check]
      (write-file root "src/api.clj" "(ns api)\n\n;; moved down\n
#_(t/ignore TSP2345 \"legacy\") (inc \"wrong\")
(defn display [] (inc #_(t/any \"migration\") \"bad\"))
(defn render [] (inc 1))")
      (is (= :passed (get-in (check {}) [:baseline :status])))
      (write-file root "src/api.clj" "(ns api)
#_(t/ignore TSP2345 \"legacy\") (inc \"wrong\")
(defn display [] (inc 1))
(defn render [] (inc #_(t/any \"migration\") \"bad\"))")
      (let [baseline (:baseline (check {}))]
        (is (= :failed (:status baseline)))
        (is (empty? (:trust-growth baseline)))
        (is (= [:any] (mapv :kind (:new-trust-sites baseline)))))
      (write-file root "src/api.clj" "(ns api)
(defn display [] (inc #_(t/any \"migration\") \"bad\"))
(defn render [] (inc #_(t/cast int?) 1))")
      (is (= {:cast {:before 0 :after 1}} (get-in (check {}) [:baseline :trust-growth]))))))

(deftest checks-public-contracts-and-referenced-specs
  (let [source (fn [type input]
                 (str "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::label " type ")
(defn label {:t/sig '[" input " :-> ::label]} [text] \"ok\")"))]
    (with-baseline (source "string?" "string?")
      (fn [root _ check]
        (write-file root "src/api.clj" (source "string?" "any?"))
        (is (= [["api/label" :any]]
               (mapv (juxt :var :kind) (get-in (check {}) [:baseline :contract-changes]))))
        (write-file root "src/api.clj" (source "(s/nilable string?)" "string?"))
        (is (= [["api/label" :return]]
               (mapv (juxt :var :kind) (get-in (check {}) [:baseline :contract-changes]))))
        (write-file root "src/api.clj" (source "string?" "(s/nilable string?)"))
        (is (= :passed (get-in (check {}) [:baseline :status])))))))

(deftest rejects-incompatible-scope-and-invalid-snapshots
  (with-baseline "(ns api)\n(inc 1)"
    (fn [root snapshot check]
      (let [reject? (fn [opts] (= [:incompatible "TSP840-04"]
                                ((juxt :status :code) (:baseline (check opts)))))]
        (testing "config, runtime and source scope"
          (is (reject? {:strict-nil true}))
          (is (reject? {:levels {'TSP2345 :off}}))
          (is (reject? {:paths ["missing"]}))
          (io/delete-file (io/file root "src/api.clj"))
          (is (reject? {}))
          (write-file root "src/api.clj" "(ns api)\n(inc 1)")
          (write-file root "baseline.edn" (pr-str (assoc snapshot :runtime ["old" "old"])))
          (is (reject? {})))
        (testing "missing and malformed baseline"
          (io/delete-file (io/file root "baseline.edn"))
          (is (reject? {}))
          (doseq [contents ["{" (str (pr-str snapshot) " nil")
                            (pr-str (assoc snapshot :version 42))]]
            (write-file root "baseline.edn" contents)
            (is (reject? {}))))))))

(deftest cache-decoder-respects-section-boundaries-and-utf8
  (let [v [(str (apply str (repeat 8189 "x")) "😀" (apply str (repeat 9000 "β")))]
        prefix "λ\n"
        start (alength (.getBytes prefix "UTF-8"))
        size (alength (.getBytes (pr-str v) "UTF-8"))
        bytes (.getBytes (str prefix (pr-str v) "{:extra 1}") "UTF-8")
        decode @#'incremental/decode-cache-section]
    (is (= v (decode bytes start size)))
    (is (nil? (decode bytes start (dec size))))
    (is (= {:extra 1} (decode bytes (+ start size) 10)))))
