(ns typespec.main-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [typespec.cancellation :as cancellation]
            [typespec.check :as check]
            [typespec.check.return-waits :as return-waits]
            [typespec.edits :as edits]
            [typespec.incremental :as incremental]
            [typespec.lsp :as lsp]
            [typespec.main :as main]
            [typespec.parse :as parse]
            [typespec.sarif :as sarif]
            [typespec.timings :as timings])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent ConcurrentHashMap LinkedBlockingQueue]))

(deftest cli-rejects-invalid-option-input
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option --strcit"
                        (#'main/parse-args ["check" "--strcit"])))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--root requires a value"
                        (#'main/parse-args ["check" "--root"])))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--sha256 requires a value"
                        (#'main/parse-args ["fix" "diagnostic-id" "--sha256" "--json"]))))

(deftest cli-accepts-options-and-literal-paths
  (is (= [{:root "project" :json true} ["check" "src" "--literal" "--json"]]
         (#'main/parse-args ["--root" "project" "check" "src" "--json" "--" "--literal" "--json"])))
  (is (= [{:help true} ["watch"]] (#'main/parse-args ["watch" "-h"]))))

(deftest check-json-and-sarif-preserve-large-single-line-reports
  (let [diagnostic {:id "fixture" :file "src/example.clj" :code "TSP2345" :severity :error
                    :pos {:row 1 :col 1 :end-row 1 :end-col 4}
                    :message "Unexpected \"λ\" at path\\name/part\nsecond line"}
        base {:trust {:cast 0 :any 0 :ignore 0}
              :source-coverage {:status :complete :found 1 :read 1 :files ["src/example.clj"] :gaps []}}
        root (io/file ".")]
    (doseq [[status diagnostics] [[0 []] [1 [diagnostic]] [1 (vec (repeat 128 diagnostic))]]
            format [:json :sarif]]
      (let [result (assoc base :diagnostics diagnostics)
            report (if (= :json format)
                     (#'main/check-report result)
                     (#'main/check-sarif root status result mapv))
            expected (str (json/write-str report) (System/lineSeparator))]
        (with-redefs-fn {#'main/run-check (constantly result)}
          (fn []
            (let [actual (with-out-str (is (= status (#'main/check-and-print root [] {format true} {}))))]
              (is (= expected actual)))))))))

(deftest json-diagnostics-are-rendered-as-the-array-is-written
  (let [out (java.io.StringWriter.)
        prefixes (atom [])
        entries (#'main/json-array (fn [x] (swap! prefixes conj (str out)) x) [1 nil 3])]
    (is (empty? @prefixes))
    (json/write entries out)
    (is (= ["[" "[1," "[1,null,"] @prefixes))
    (is (= "[1,null,3]" (str out)))))

(deftest nested-analysis-timers-credit-only-the-innermost-check
  (let [clock (long-array 4)
        idle (timings/switch-check! clock 2 100)
        outer (timings/switch-check! clock 3 115)
        inner (timings/switch-check! clock 3 120)]
    (timings/switch-check! clock inner 125)
    (timings/switch-check! clock outer 130)
    (timings/switch-check! clock idle 140)
    (is (= [0 140 25 15] (vec clock)))))

(deftest analysis-counts-track-entries-across-workers-without-counting-resumes
  (let [out (java.io.StringWriter.)]
    (binding [*err* out]
      (timings/run true
        #(timings/measured :narrowing
           (do (timings/measured :narrowing 1)
               (try (timings/measured :assignability (throw (Exception.)))
                    (catch Exception _ nil))
               @(future (timings/measured :callback-inference 2))))))
    (let [report (json/read-str (str out) :key-fn keyword)]
      (is (= {:narrowing 2 :assignability 1 :callback-inference 1 :return-inference 0 :java-overloads 0
              :return-check 0 :malli-schema 0 :return-wait 0}
             (:analysis-counts report)))
      (is (= (set (keys (:analysis-ms report))) (set (keys (:analysis-counts report))))))))

(deftest waiting-for-an-inferred-return-pauses-the-calling-check
  (let [out (java.io.StringWriter.)
        waits (java.util.IdentityHashMap.)
        current (Thread/currentThread)
        ready (java.util.concurrent.CountDownLatch. 0)]
    (binding [*err* out]
      (timings/run true
        #(timings/measured :callback-inference
           (do (#'return-waits/await-return! waits current current ready nil)
               (#'return-waits/await-return! waits current (Object.) ready nil)))))
    (let [report (json/read-str (str out) :key-fn keyword)]
      (is (.isEmpty waits))
      (is (= 1 (get-in report [:analysis-counts :callback-inference])))
      (is (= 1 (get-in report [:analysis-counts :return-wait])))
      (is (number? (get-in report [:analysis-us-per-call :return-wait])))
      (is (= (get-in report [:worker-ms :return-wait])
             (get-in report [:analysis-ms :return-wait]))))))

(deftest extended-diagnostics-separate-schema-reading-from-checking-returns
  (let [file (parse/parse-string "sample.clj" "(ns sample (:require [malli.experimental :as m]))
(m/defn f :- :string [n :- :int] n)")
        opts {:macro-contracts '{malli.experimental/defn {:shape :malli-defn :read-schemas? true}}}
        out (java.io.StringWriter.)
        result (binding [*err* out] (timings/run true #(check/check-files [file] opts)))
        report (json/read-str (str out) :key-fn keyword)]
    (is (= ["TSP2322"] (mapv :code (:diagnostics result))))
    (doseq [k [:malli-schema :return-check]]
      (is (pos? (get-in report [:analysis-counts k])))
      (is (number? (get-in report [:analysis-us-per-call k]))))))

(deftest per-call-time-uses-worker-totals-before-rounding
  (let [worker (fn [nanos calls]
                 (doto (.get ^ThreadLocal (#'timings/check-clocks (atom [])))
                   (aset-long 2 nanos)
                   (aset-long (+ 2 (count @#'timings/checks)) calls)))
        report (#'timings/report {} 20000 [(worker 500 1) (worker 2550 3)])
        out (with-out-str (#'timings/print-report report))]
    (is (= {:assignability 0.763} (:analysis-us-per-call report)))
    (is (re-find #"assignability.*4 calls.*us/call" out))
    (is (not (re-find #"narrowing.*us/call" out)))
    (is (= {} (:analysis-us-per-call (#'timings/report {} 0 []))))))

(deftest analysis-timers-are-local-to-a-worker-and-restored-on-throw
  (let [clocks (#'timings/check-clocks (atom []))]
    (binding [timings/*check-clocks* clocks]
      (let [^longs clock (.get ^ThreadLocal clocks)]
        (timings/measured :narrowing
          (let [active (aget clock 0)
                other @(future (.get ^ThreadLocal timings/*check-clocks*))]
            (is (not (identical? clock other)))
            (is (pos? active))
            (is (thrown? Exception (timings/measured :assignability (throw (Exception.)))))
            (is (= active (aget clock 0)))))
        (is (zero? (aget clock 0)))))))

(deftest extended-diagnostics-explain-return-cache-misses
  (let [source "(ns timed)
(defn f [x] (if (some? x) (inc x) 0))
(defn g [x] (f x))
(f 1)
(g 2)"
        read-counts (fn [parallel?]
                      (let [out (java.io.StringWriter.)]
                        (binding [*err* out]
                          (timings/run true
                            #(check/check-files [(parse/parse-string "timed.clj" source)]
                                                {::check/parallel-bodies parallel?
                                                 ::check/diagnostics-only true})))
                        (:counts (json/read-str (str out) :key-fn keyword))))
        enabled (read-counts true)
        bypassed (read-counts false)]
    (is (pos? (:return-miss-empty enabled)))
    (is (= (:returns-computed enabled) (reduce + (map enabled timings/return-misses))))
    (is (= (:returns-computed enabled) (reduce + (map enabled timings/return-outcomes))))
    (is (<= 0 (:return-empty-repeat enabled) (:return-miss-empty enabled)))
    (is (pos? (:return-bypass bypassed)))
    (is (zero? (:returns-computed bypassed)))))

(deftest repeated-empty-reads-distinguish-uncacheable-computations
  (let [stats (#'check/return-counters)
        entry (volatile! nil)
        run (fn [slot f] (#'check/memoized-return slot {:opts {::check/parallel-bodies true}} f))
        count-of (fn [k] (.sum ^java.util.concurrent.atomic.LongAdder (get stats k)))]
    (with-bindings {#'check/*return-stats* stats #'check/*rets* (atom {}) #'check/*diags* (atom [])}
      (run entry (fn [_] (swap! check/*diags* conj :diagnostic)))
      (run entry (fn [_] (vreset! @#'check/*nested-definition* true)))
      (is (nil? @entry))
      (run entry (constantly :value))
      (is (= :value (run entry (constantly :unexpected))))
      (run (volatile! nil) (constantly :other))
      (is (= [4 2 1 1 2 1]
             (mapv count-of [:return-miss-empty :return-empty-repeat :return-skip-observations
                             :return-skip-definition :return-stored :reused]))))))

(deftest extended-diagnostics-stay-out-of-output-and-cache
  (let [root (.toFile (Files/createTempDirectory "typespec-timing" (make-array FileAttribute 0)))
        file (io/file root "src/private_client.clj")
        run (fn [flags incremental?]
              (let [[opts args] (#'main/parse-args (conj flags "src"))
                    status (volatile! nil)
                    err (java.io.StringWriter.)
                    out (binding [*err* err]
                          (with-out-str
                            (vreset! status (#'main/check-cli root args opts {:incremental incremental?} nil))))]
                [@status out (str err)]))]
    (try
      (io/make-parents file)
      (spit file "(ns private-client)\n(defn hidden [] (inc \"private-value\"))")
      (let [[code out err] (run ["--json"] false)
            [status measured stats] (run ["--json" "--extendedDiagnostics"] false)
            {:keys [counts total-ms wall-ms worker-ms analysis-ms analysis-us-per-call check-ms]} (json/read-str stats :key-fn keyword)]
        (is (= 1 code status))
        (is (= out measured))
        (is (empty? err))
        (is (not (re-find #"private[-_](client|value)|hidden|\.clj" stats)))
        (is (= [1 1 0] (mapv counts [:files :errors :reused-files])))
        (is (= #{:narrowing :assignability :return-inference :callback-inference :java-overloads
                 :return-check :malli-schema :return-wait}
               (set (keys analysis-ms))))
        (is (pos? (:assignability analysis-ms)))
        (is (number? (:assignability analysis-us-per-call)))
        (is (every? pos? [(:inputs wall-ms) (:environment wall-ms) (:bodies wall-ms)
                          (:parse worker-ms) (:output wall-ms) check-ms total-ms]))
        (is (< (abs (- total-ms (reduce + (vals wall-ms)))) 0.02)))
      (let [[code out] (run ["--json"] false)
            [status measured stats] (run ["--json" "--slow-forms" "2"] false)
            forms (:slow-forms (json/read-str stats :key-fn keyword))]
        (is (= code status))
        (is (= out measured))
        (is (= ["src/private_client.clj" "src/private_client.clj"] (mapv :file forms)))
        (is (not (re-find #"typespec-timing|private-value|hidden" stats))))
      (let [[code out] (run ["--json"] true)
            [status measured stats] (run ["--json" "--extended-diagnostics"] true)
            {:keys [counts wall-ms worker-ms]} (json/read-str stats :key-fn keyword)]
        (is (= 1 code status))
        (is (= (:diagnostics (json/read-str out :key-fn keyword))
               (:diagnostics (json/read-str measured :key-fn keyword))))
        (is (= 1 (:reused-files counts)))
        (is (every? zero? [(:bodies wall-ms) (:parse worker-ms)])))
      (let [[_ _ stats] (run ["--json" "--slow-forms" "5"] true)]
        (is (= [] (:slow-forms (json/read-str stats :key-fn keyword)))))
      (let [[_ _ stats] (run ["--summary" "--slow-forms" "2"] false)]
        (is (str/includes? stats "Slowest top-level forms"))
        (is (str/includes? stats "src/private_client.clj:2:1")))
      (spit file "(ns private-client)\n(def answer 42)")
      (let [[status out err] (run ["--extended-diagnostics" "--summary"] false)]
        (is (= 0 status))
        (is (not (str/includes? out "Elapsed time")))
        (is (str/includes? err "Type checking (subtotal)"))
        (is (str/includes? err "Selected checks"))
        (is (not (str/includes? err "private-client"))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"supported by check"
                            (#'main/dispatch-command {:extended-diagnostics true} "coverage" [])))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest check-summary-keeps-counts-exit-and-source-gates
  (let [root (.toFile (Files/createTempDirectory "typespec-summary" (make-array FileAttribute 0)))
        [opts args] (#'main/parse-args ["--summary" "--stdin" "sample.clj"])
        run (fn [source options]
              (let [input (ByteArrayInputStream. (.getBytes ^String source StandardCharsets/UTF_8))
                    status (volatile! nil)
                    out (with-out-str (vreset! status (#'main/check-cli root args options {} input)))]
                [@status out]))
        source "(ns sample)\n(defn f [x] (inc x) (dec x))\n(->)\n(inc \"one\")\n(dec \"two\")"]
    (try
      (.mkdir (io/file root "src"))
      (let [[status text] (run source opts)
            [full-status full] (run source (dissoc opts :summary))]
        (is (= 1 status full-status))
        (is (str/starts-with? text "3 error(s), 2 warning(s). Trust: 0 cast, 0 any, 0 ignore."))
        (is (str/includes? text "Sources complete. Found 1, read 1."))
        (is (re-find #"(?s)Errors by code.*2  sample.clj:4:6  TSP2345.*1  sample.clj:3:1  TSP2554.*Warnings by code.*2  sample.clj:2:.*TSP210-01" text))
        (is (str/includes? text "parameter x has no type"))
        (is (str/includes? text "2 diagnostic(s), 1 known origin(s)"))
        (is (not (str/includes? text "sample.clj:5:6")))
        (is (str/includes? full "sample.clj:5:6")))
      (let [[status text] (run "(ns sample) (inc 1)" opts)]
        (is (= 0 status))
        (is (str/includes? text "0 error(s), 0 warning(s)."))
        (is (not (str/includes? text "by code"))))
      (let [[status text] (run "(ns sample) (" (assoc opts :require-complete-sources true))]
        (is (= 1 status))
        (is (str/includes? text "Sources partial."))
        (is (str/includes? text "--require-complete-sources")))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest text-selection-does-not-change-the-check-result
  (let [root (.toFile (Files/createTempDirectory "typespec-filter" (make-array FileAttribute 0)))
        run (fn [source & flags]
              (let [[opts args] (#'main/parse-args (into ["--stdin" "sample.clj"] flags))
                    input (ByteArrayInputStream. (.getBytes ^String source StandardCharsets/UTF_8))
                    status (volatile! nil)
                    out (with-out-str (vreset! status (#'main/check-cli root args opts {} input)))]
                [@status out]))
        valid "(ns sample)\n(defn f [x] (inc x))"
        invalid (str valid "\n(inc :bad)\n(inc)")]
    (try
      (.mkdir (io/file root "src"))
      (let [[status text] (run invalid "--focus" "./sample.clj" "--code" "TSP2554")]
        (is (= 1 status))
        (is (str/includes? text "Matched 1 of 3"))
        (is (str/includes? text "TSP2554")))
      (let [[status text] (run valid "--errors-only")]
        (is (= 0 status))
        (is (str/includes? text "Matched 0 of 1"))
        (is (str/includes? text "0 error(s), 1 warning(s). Trust: 0 cast, 0 any, 0 ignore."))
        (is (not (str/includes? text "TSP210-01"))))
      (let [[status text] (run invalid "--code" "TSP210-01" "--code" "TSP2554" "--code" "TSP2554")]
        (is (= 1 status))
        (is (str/includes? text "Matched 2 of 3"))
        (is (str/includes? text "parameter x has no type"))
        (is (str/includes? text "TSP2554"))
        (is (not (str/includes? text "TSP2345"))))
      (let [[status text] (run invalid "--summary" "--errors-only" "--code" "TSP210-01")]
        (is (= 1 status))
        (is (str/includes? text "Matched 0 of 3"))
        (is (str/includes? text "2 error(s), 1 warning(s)."))
        (is (str/includes? text "Sources complete. Found 1, read 1."))
        (is (not (re-find #"Unknown types|by code|TSP" text))))
      (let [source (str invalid "\n(defn total [f xs] (reduce f 0 xs))")
            [status text] (run source "--reason" "accumulator")
            [_ combined] (run source "--summary" "--reason" "unknown" "--reason" "accumulator")
            [_ filtered] (run source "--reason" "unknown" "--origin" "untyped-parameter")]
        (is (= 1 status))
        (is (str/includes? text "Matched 1 of 4") text)
        (is (str/includes? text "reduce accumulator is not checked"))
        (is (not (str/includes? text "TSP2345")))
        (is (str/includes? combined "Matched 2 of 4") combined)
        (is (str/includes? filtered "Matched 1 of 4"))
        (is (str/includes? filtered "parameter x has no type")))
      (let [[status text] (run valid "--origin" "untyped-parameter")]
        (is (= 0 status))
        (is (str/includes? text "Matched 1 of 1"))
        (is (str/includes? text "parameter x has no type")))
      (let [mixed (str invalid "\n(inc missing)\n(defn g [flag x y] (inc (if flag x y)))")
            [status text] (run mixed "--origin" "unknown" "--origin" "unresolved-value"
                               "--origin" "unknown" "--code" "TSP210-01")]
        (is (= 1 status))
        (is (str/includes? text "Matched 2 of 5"))
        (is (str/includes? text "could not resolve the value of missing"))
        (is (str/includes? text "1 diagnostic(s) with unknown origin"))
        (is (not (str/includes? text "parameter x has no type"))))
      (let [[status text] (run invalid "--summary" "--errors-only" "--origin" "untyped-parameter")]
        (is (= 1 status))
        (is (str/includes? text "Matched 0 of 3"))
        (is (str/includes? text "2 error(s), 1 warning(s).")))
      (let [[status text] (run invalid "--summary" "--errors-only")]
        (is (= 1 status))
        (is (str/includes? text "Errors by code"))
        (is (not (str/includes? text "Warnings by code"))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest diagnostic-selection-requires-valid-codes-and-check-text-output
  (doseq [args [["--code"] ["--code" "--summary"] ["--code" "TSP"] ["--code" "TSP210-01x"]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--code" (#'main/parse-args args))))
  (doseq [args [["--reason"] ["--reason" "--summary"] ["--reason" ":unknown"] ["--reason" "a/b"]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--reason" (#'main/parse-args args))))
  (doseq [args [["--origin"] ["--origin" "--summary"] ["--origin" "untyped-param"] ["--origin" ":unknown"]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--origin" (#'main/parse-args args))))
  (doseq [args [["--focus"] ["--focus" "--summary"] ["--focus" " "]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--focus" (#'main/parse-args args))))
  (doseq [args [["--related"] ["--related" "--summary"] ["--related" ":1:2"] ["--related" "a.clj:1"]
                ["--related" "a.clj:0:1"] ["--related" "a.clj:1:0"] ["--related" "a.clj:1:-2"]
                ["--related" "a.clj:1:999999999999999999999"]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--related" (#'main/parse-args args))))
  (doseq [flags [["--errors-only"] ["--reason" "accumulator"] ["--code" "TSP2345"] ["--origin" "missing-extern"] ["--focus" "src"]
                 ["--related" "a.clj:1:2"]]
          [cmd format] [["coverage" {}] ["check" {:json true}] ["check" {:sarif true}]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--errors-only|--code|--origin|--reason|--focus|--related"
                          (#'main/dispatch-command (merge (first (#'main/parse-args flags)) format) cmd [])))))

(deftest check-summary-rejects-conflicting-output-modes
  (doseq [[command opts] [["check" {:json true}] ["check" {:sarif true}] ["coverage" {}]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--summary"
                          (#'main/dispatch-command (assoc opts :summary true) command [])))))

(deftest check-reports-source-coverage-and-can-require-sources
  (let [root (.toFile (Files/createTempDirectory "typespec-source-coverage" (make-array FileAttribute 0)))
        valid (io/file root "src/valid.clj")
        broken (io/file root "src/broken.cljc")
        run (fn [paths flags config]
              (let [[opts args] (#'main/parse-args (into (into ["--json"] flags) paths))
                    status (volatile! nil)
                    out (with-out-str (vreset! status (#'main/check-cli root args opts config nil)))]
                [@status (json/read-str out :key-fn keyword)]))
        summary (fn [[status report]] [status (:source-coverage report)])
        empty-report {:status "empty" :found 0 :read 0 :files [] :gaps []}
        valid-report {:status "complete" :found 1 :read 1 :files ["src/valid.clj"] :gaps []}]
    (try
      (let [partial (assoc empty-report :status "partial" :gaps [{:file "src" :reason "missing-path"}])]
        (is (= [0 partial] (summary (run [] [] {}))))
        (is (= [1 (assoc partial :require-complete-sources true)]
               (summary (run [] ["--require-complete-sources"] {})))))
      (io/make-parents valid)
      (is (= [0 empty-report] (summary (run ["src"] [] {}))))
      (is (= [1 (assoc empty-report :require-sources true)]
             (summary (run ["src"] ["--require-sources"] {}))))
      (is (= [0 empty-report] (summary (run [] [] {:paths []}))))
      (is (= [0 empty-report] (summary (run [] ["--require-complete-sources"] {:paths []}))))
      (spit valid "(ns valid)\n(def answer 42)\n")
      (is (= [0 valid-report] (summary (run ["src" "src/valid.clj"] ["--require-sources"] {}))))
      (is (= [0 valid-report] (summary (run ["src"] ["--require-complete-sources"] {}))))
      (is (= [0 valid-report] (summary (run ["src"] [] {:incremental true}))))
      (let [[_ report :as result] (run ["src"] [] {:incremental true})]
        (is (= [0 valid-report] (summary result)))
        (is (= {:checked 0 :reused 1} (:incremental report))))
      (spit broken "(ns broken)\n(")
      (let [[status {:keys [source-coverage diagnostics]}] (run ["src"] [] {})
            [diagnostic] diagnostics]
        (is (= 1 status))
        (is (= "TSP9005" (:code diagnostic)))
        (is (= {:status "partial" :found 2 :read 1 :files ["src/valid.clj"]
                :gaps [{:file "src/broken.cljc" :reason "parse-error" :range (:range diagnostic)}]}
               source-coverage)))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest bad-string-escapes-leave-a-partial-report-and-recover-after-an-edit
  (let [root (.toFile (Files/createTempDirectory "typespec-string-escape" (make-array FileAttribute 0)))
        broken (io/file root "src/broken.clj")
        other (io/file root "src/other.clj")
        run (fn [incremental?]
              (let [status (volatile! nil)
                    output (with-out-str
                             (vreset! status (#'main/check-cli root ["src"] {:json true}
                                                              {:incremental incremental?} nil)))]
                [@status (json/read-str output :key-fn keyword)]))]
    (try
      (io/make-parents broken)
      (spit other "(ns other)\n(inc \"oops\")")
      (spit broken "(ns broken)\n(def s \"bad\\q\")")
      (doseq [incremental? [false true]]
        (let [[exit {:keys [diagnostics source-coverage]}] (run incremental?)]
          (is (= 1 exit))
          (is (= [["TSP9005" [2 8]] ["TSP2345" [2 6]]]
                 (mapv (juxt :code #(get-in % [:range :start])) diagnostics)))
          (is (= ["partial" 2 1 ["src/other.clj"]]
                 ((juxt :status :found :read :files) source-coverage)))
          (is (= [2 8] (get-in source-coverage [:gaps 0 :range :start])))))
      (spit broken "(ns broken)\n(def s \"good\\n\")")
      (spit other "(ns other)\n(inc 1)")
      (let [[exit {:keys [diagnostics source-coverage]}] (run true)]
        (is (= [0 [] "complete" 2] [exit diagnostics (:status source-coverage) (:read source-coverage)])))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest check-reports-malformed-utf8-and-keeps-valid-source-inputs
  (let [root (.toFile (Files/createTempDirectory "typespec-source-encoding" (make-array FileAttribute 0)))
        valid (io/file root "src/valid.clj")
        changed (io/file root "src/changed.clj")
        prefix "(ns changed)\n;; "
        run (fn [incremental?]
              (let [status (volatile! nil)
                    output (with-out-str
                             (vreset! status (#'main/check-cli root ["src"]
                                                              {:json true :require-complete-sources true}
                                                              {:incremental incremental?} nil)))]
                [@status (json/read-str output :key-fn keyword)]))]
    (try
      (io/make-parents valid)
      (spit valid "(ns valid)\n(def message \"literal \uFFFD character\")\n" :encoding "UTF-8")
      (spit changed (str prefix "first valid version") :encoding "UTF-8")
      (is (= [0 "complete"] (let [[status report] (run true)] [status (get-in report [:source-coverage :status])])))
      (with-open [stream (io/output-stream changed)]
        (.write stream (.getBytes prefix StandardCharsets/UTF_8))
        (.write stream (int 0xFF)))
      (doseq [incremental? [false true]]
        (let [[status {:keys [source-coverage diagnostics]}] (run incremental?)
              [diagnostic] diagnostics]
          (is (= 1 status))
          (is (= ["TSP9006" ["invalid-source-encoding"]]
                 ((juxt :code :reasons) diagnostic)))
          (is (= {:status "partial" :found 2 :read 1 :files ["src/valid.clj"]
                  :gaps [{:file "src/changed.clj" :reason "invalid-source-encoding" :range (:range diagnostic)}]
                  :require-complete-sources true}
                 source-coverage))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"source file is not valid UTF-8"
                            (main/run-baseline root ["src"] {})))
      (spit changed (str prefix "repaired \uFFFD character") :encoding "UTF-8")
      (let [[status report] (run true)]
        (is (= [0 "complete" 2 []]
               [status (get-in report [:source-coverage :status]) (get-in report [:source-coverage :read])
                (:diagnostics report)])))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest text-check-shows-a-short-list-of-files-and-source-gaps
  (let [root (.toFile (Files/createTempDirectory "typespec-source-paths" (make-array FileAttribute 0)))
        paths (mapv #(str "src/file" % ".clj") (range 6))
        run (fn []
              (let [status (volatile! nil)
                    output (with-out-str (vreset! status (#'main/check-cli root ["src"] {} {} nil)))]
                [@status (str/split-lines output)]))]
    (try
      (doseq [[i path] (map-indexed vector paths)]
        (let [file (io/file root path)]
          (io/make-parents file)
          (spit file (str "(ns file" i ")"))))
      (let [[status lines] (run)]
        (is (= 0 status))
        (is (= (concat ["Sources complete. Found 6, read 6." "Files read."]
                       (map #(str "  " %) (take 5 paths))
                       ["  1 more file(s). See --json for all paths."])
               (drop-while #(not (str/starts-with? % "Sources ")) lines))))
      (spit (io/file root (first paths)) "(ns file0)\n(")
      (let [[status lines] (run)]
        (is (= 1 status))
        (is (= (concat ["Sources partial. Found 6, read 5." "Files read."]
                       (map #(str "  " %) (rest paths))
                       ["Source input gaps." "  src/file0.clj:2:2 (parse-error)"])
               (drop-while #(not (str/starts-with? % "Sources ")) lines))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest source-coverage-reports-unresolved-links-on-cache-hits
  (let [attrs (make-array FileAttribute 0)
        root (Files/createTempDirectory "typespec-unresolved-link" attrs)
        valid (.resolve root "src/valid.clj")
        link (.resolve root "src/linked.clj")
        target (.resolve root "outside.clj")
        run (fn [require-complete? & [paths]]
              (let [status (volatile! nil)
                    output (with-out-str
                             (vreset! status (#'main/check-cli (.toFile root) (or paths ["src"])
                                                              {:json true :require-complete-sources require-complete?}
                                                              {:incremental true} nil)))]
                [@status (json/read-str output :key-fn keyword)]))
        complete {:status "complete" :found 1 :read 1 :files ["src/valid.clj"] :gaps []}
        partial (assoc complete :status "partial" :gaps [{:file "src/linked.clj" :reason "unresolved-link"}])]
    (try
      (when (.supportsFileAttributeView (Files/getFileStore root) "posix")
        (io/make-parents (.toFile valid))
        (spit (.toFile valid) "(ns valid)")
        (let [[status report] (run true)]
          (is (= [0 complete] [status (:source-coverage report)])))
        (Files/createSymbolicLink link target attrs)
        (let [[status report] (run false)]
          (is (= [0 partial] [status (:source-coverage report)]))
          (is (= {:checked 0 :reused 1} (:incremental report)))
          (is (empty? (:diagnostics report))))
        (let [[status report] (run true ["src" "./src" (str (.resolve root "src"))])]
          (is (= [1 (assoc partial :require-complete-sources true)] [status (:source-coverage report)])))
        (spit (.toFile target) "(ns linked)")
        (let [[status report] (run true)]
          (is (= [0 (assoc complete :found 2 :read 2 :files ["src/linked.clj" "src/valid.clj"])]
                 [status (:source-coverage report)]))))
      (finally
        (Files/deleteIfExists link)
        (doseq [file (reverse (file-seq (.toFile root)))] (io/delete-file file true))))))

(deftest check-uses-an-explicit-config-with-the-project-root
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-explicit-config" (make-array FileAttribute 0))))
        source (io/file root "src/project.clj")
        default (io/file root "typespec.edn")
        custom (io/file root "profiles/strict.edn")
        default-text "{:paths [\"unused\"]}"
        check (fn [options]
                (let [result (volatile! nil)
                      output (with-out-str (vreset! result (#'main/check-cli root [] {:json true} options nil)))]
                  [@result (json/read-str output :key-fn keyword)]))]
    (try
      (io/make-parents source)
      (io/make-parents custom)
      (spit source "(ns project)\n(defn length [x] (.length ^String x))\n")
      (spit default default-text)
      (spit custom "{:paths [\"src\"] :strict-nil true :incremental true}")
      (let [[opts args] (#'main/parse-args ["check" "--config" "profiles/strict.edn"])
            [first-status first-report] (check opts)
            [second-status second-report] (check {:config-file (.getPath custom)})]
        (is (= ["check"] args))
        (is (= [1 1] [first-status second-status]))
        (is (= [["src/project.clj" "TSP2531"]] (mapv (juxt :file :code) (:diagnostics first-report))))
        (is (= (:diagnostics first-report) (:diagnostics second-report)))
        (is (= {:checked 1 :reused 0} (:incremental first-report)))
        (is (= {:checked 0 :reused 1} (:incremental second-report)))
        (is (= 0 (:files (main/run-check root [] {}))))
        (is (= default-text (slurp default))))
      (spit custom "{:paths [\"src\"] :strict-nil false :incremental true}")
      (let [[status report] (check {:config-file "profiles/strict.edn"})]
        (is (= 0 status))
        (is (empty? (:diagnostics report)))
        (is (= {:checked 1 :reused 0} (:incremental report))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"source path does not exist: unused"
                            (check {})))
      (spit custom "{:paths [\"src\" \"not-checked\"]}")
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"source path does not exist: not-checked"
                            (check {:config-file "profiles/strict.edn"})))
      (let [status (volatile! nil)]
        (with-out-str
          (vreset! status (#'main/check-cli root ["src"] {:json true} {:config-file "profiles/strict.edn"} nil)))
        (is (= 0 @status)))
      (spit custom "[:invalid]")
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"cannot read config .*strict.edn.*expected an EDN map"
                            (check {:config-file "profiles/strict.edn"})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"cannot read config .*missing.edn"
                            (check {:config-file "missing.edn"})))
      (spit default "[:invalid]")
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"cannot read config .*typespec.edn.*expected an EDN map"
                            (check {})))
      (spit default "{:paths [\"src\"]} []")
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"cannot read config .*typespec.edn.*expected a single EDN map"
                            (check {})))
      (spit default "; use default paths\n")
      (is (= 0 (first (check {}))))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest checking-many-files-keeps-reader-errors-and-file-order
  (let [root (.toFile (Files/createTempDirectory "typespec-many-files" (make-array FileAttribute 0)))
        directory (io/file root "src")]
    (try
      (.mkdirs directory)
      (dotimes [i 128]
        (spit (io/file directory (str "generated" i ".clj")) (str "(ns generated" i ")")))
      (spit (io/file directory "first.clj") "(ns first)\n(inc \"wrong\")")
      (spit (io/file directory "last.clj") "(ns last)\n(")
      (let [checked (main/run-check root [] {::check/diagnostics-only true})]
        (is (= 130 (:files checked)))
        (is (= [["src/first.clj" "TSP2345"] ["src/last.clj" "TSP9005"]]
               (mapv (juxt :file :code) (:diagnostics checked)))))
      (finally
        (doseq [file (reverse (file-seq root))]
          (io/delete-file file true))))))

(deftest cli-checks-stdin-as-one-source-in-the-project
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-stdin-check" (make-array FileAttribute 0))))
        provider (io/file root "src/provider.clj")
        client (io/file root "src/client.clj")
        config (io/file root "typespec.edn")
        cache (io/file root ".typespec/check-cache.edn")
        saved "(ns provider)\n(defn value {:t/sig '[:-> string?]} [] \"saved\")"
        bytes (fn [value] (ByteArrayInputStream. (.getBytes ^String value StandardCharsets/UTF_8)))
        run (fn [args source]
              (let [status (volatile! nil)
                    output (with-out-str
                             (vreset! status (#'main/check-cli root args {:stdin true :json true} {} (bytes source))))]
                [@status (json/read-str output :key-fn keyword)]))]
    (try
      (io/make-parents provider)
      (spit provider saved)
      (spit client "(ns client (:require [provider :as p]))\n(subs (p/value) 0)")
      (spit config "{:incremental true :baseline \"missing.edn\"}")
      (main/run-check root [] {:baseline nil ::check/diagnostics-only true})
      (let [stored (slurp cache)
            [status report] (run ["src/provider.clj"] "(ns provider)\n(defn value {:t/sig '[:-> int?]} [] 0)")
            [draft-status draft] (run ["src/draft.cljc" "src"] "(ns draft)\n#?(:clj (inc :wrong) :cljs 0)")]
        (is (= 1 status))
        (is (= [["src/client.clj" "TSP2345"]] (mapv (juxt :file :code) (:diagnostics report))))
        (is (not-any? #(contains? report %) [:baseline :incremental]))
        (is (= 1 draft-status))
        (is (= [["src/draft.cljc" "TSP2345"]] (mapv (juxt :file :code) (:diagnostics draft))))
        (is (= saved (slurp provider)))
        (is (= stored (slurp cache)))
        (is (not (.exists (io/file root "src/draft.cljc")))))
      (spit config "{:paths [\"src/draft.cljc\"]}")
      (let [[status report] (run ["src/draft.cljc"] "(ns draft)\n(inc :wrong)")]
        (is (= 1 status))
        (is (= [["src/draft.cljc" "TSP2345"]] (mapv (juxt :file :code) (:diagnostics report)))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"check --stdin requires a .clj or .cljc file name"
                            (run [] "")))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest check-exports-sarif-with-repository-relative-locations
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-sarif" (make-array FileAttribute 0))))
        file (io/file root "src/space #.clj")
        status (volatile! nil)]
    (try
      (io/make-parents file)
      (spit file "(ns check-sarif)\n[\"😀\" (inc :wrong)]\n")
      (let [output (with-out-str (vreset! status (#'main/check-cli root [] {:sarif true} {} nil)))
            report (json/read-str output :key-fn keyword)
            [run] (:runs report)
            [result] (:results run)
            location (-> result :locations first :physicalLocation)
            [external] (:results (first (:runs (sarif/report root 1 [{:code "TSP2345" :severity :warning
                                                                   :message "warning" :file "classpath:plugin/x.edn"
                                                                   :related [{:file "src/space #.clj" :message "related"
                                                                              :pos {:row 2 :col 2}}]}]))))]
        (is (= "2.1.0" (:version report)))
        (is (= 1 @status))
        (is (= [{:executionSuccessful true :exitCode 1}] (:invocations run)))
        (is (= ["TSP2345"] (mapv :id (get-in run [:tool :driver :rules]))))
        (is (= "utf16CodeUnits" (:columnKind run)))
        (is (= "error" (:level result)))
        (is (= {:uri "src/space%20%23.clj" :uriBaseId "%SRCROOT%"} (:artifactLocation location)))
        (is (= {:startLine 2 :startColumn 12 :endColumn 18 :endLine 2} (:region location)))
        (is (= "warning" (:level external)))
        (is (= "classpath:plugin/x.edn" (get-in external [:locations 0 :physicalLocation :artifactLocation :uri])))
        (is (= {:id 1 :message {:text "related"}
                :physicalLocation {:artifactLocation (:artifactLocation location) :region {:startLine 2 :startColumn 2}}}
               (first (:relatedLocations external)))))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest source-paths-resolve-consistently-across-commands
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-cli-paths" (make-array FileAttribute 0))))
        file (io/file root "src/entry.clj")
        relative ["src/entry.clj"]
        absolute [(str file)]]
    (try
      (io/make-parents file)
      (spit file "(ns entry)\n(inc :x)\n")
      (let [explicit (main/run-check root absolute {})
            paths ["src" "./src" "src/./entry.clj" (str file)]
            overlap (main/run-check root paths {})]
        (is (= [["src/entry.clj" "TSP2345"]] (mapv (juxt :file :code) (:diagnostics explicit))))
        (is (= (select-keys explicit [:diagnostics :source-coverage])
               (select-keys overlap [:diagnostics :source-coverage])
               (select-keys (main/run-check root (reverse paths) {}) [:diagnostics :source-coverage])))
        (is (= [1 1 ["src/entry.clj"]]
               ((juxt :found :read :files) (:source-coverage overlap)))))
      (is (= (main/run-baseline root relative {}) (main/run-baseline root absolute {})))
      (is (= [file] (:sources (#'main/watched-inputs root absolute {}))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"source path does not exist: missing"
                            (#'main/validate-check-paths! root ["missing"])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"project root is not a directory"
                            (#'main/validate-check-paths! file [])))
      (finally (doseq [entry (reverse (file-seq root))] (io/delete-file entry true))))))

(deftest source-paths-keep-parents-resolved-through-links
  (let [attrs (make-array FileAttribute 0)
        root (.toRealPath (Files/createTempDirectory "typespec-source-parent" attrs)
                          (make-array java.nio.file.LinkOption 0))
        nested (.resolve root "nested")
        destination (.resolve nested "child")
        link (.resolve root "link")
        alias (.resolve root "alias.clj")]
    (try
      (when (.supportsFileAttributeView (Files/getFileStore root) "posix")
        (Files/createDirectories destination attrs)
        (Files/createSymbolicLink link destination attrs)
        (spit (.toFile (.resolve root "entry.clj")) "(ns entry) (inc 1)")
        (spit (.toFile (.resolve nested "entry.clj")) "(ns nested.entry) (inc :bad)")
        (let [{:keys [source-coverage diagnostics]} (main/run-check (.toFile root) ["entry.clj" "link/../entry.clj"] {})]
          (is (= ["entry.clj" "link/../entry.clj"] (:files source-coverage)))
          (is (= [["link/../entry.clj" "TSP2345"]] (mapv (juxt :file :code) diagnostics))))
        (Files/createSymbolicLink alias (.resolve nested "entry.clj") attrs)
        (let [{:keys [source-coverage diagnostics]} (main/run-check (.toFile root) ["nested" "alias.clj" "./alias.clj"] {})]
          (is (= ["nested/entry.clj"] (:files source-coverage)))
          (is (= [["nested/entry.clj" "TSP2345"]] (mapv (juxt :file :code) diagnostics)))))
      (finally
        (Files/deleteIfExists alias)
        (Files/deleteIfExists link)
        (doseq [entry (reverse (file-seq (.toFile root)))] (io/delete-file entry true))))))

(deftest serve-reports-each-request-and-reuses-unchanged-asts
  (let [root (.toFile (Files/createTempDirectory "typespec-editor-session" (make-array FileAttribute 0)))
        entry (io/file root "src/entry.clj")
        saved "(ns entry)\n(inc 1)"
        buffer "(ns entry)\n(do (inc :x) (str :label))"
        type-request {:command "type-at" :file "src/entry.clj" :line 2 :column 1}
        input (str/join "\n" [(json/write-str {:id 1 :command "check"})
                              (json/write-str (assoc type-request :id 2 :text buffer))
                              (json/write-str {:id 3 :command "check" :file "src/entry.clj" :text buffer})
                              "{\"id\":4,\"command\":\"check\"} {}"
                              (json/write-str (assoc type-request :id 5 :column 0))
                              (json/write-str (assoc type-request :id "disk"))])
        calls (atom [])
        parse-source parse/parse-string]
    (try
      (io/make-parents entry)
      (spit entry saved)
      (spit (io/file root "src/other.clj") "(ns other)\n(inc 2)")
      (let [output (with-redefs [parse/parse-string (fn [file text]
                                                     (swap! calls conj [file text])
                                                     (parse-source file text))]
                     (with-out-str (with-in-str input (#'main/serve! root nil {}))))
            [initial hover edited malformed bad-position disk :as responses]
            (mapv #(json/read-str % :key-fn keyword) (str/split-lines output))]
        (is (= [1 2 3 nil 5 "disk"] (mapv :id responses)))
        (is (every? #(= 1 (:version %)) responses))
        (is (empty? (:diagnostics initial)))
        (is (= "\":label\"" (:type hover)))
        (is (= (edits/text-sha buffer) (:file_sha hover)))
        (is (= ["TSP2345"] (mapv :code (:diagnostics edited))))
        (is (= "expected one JSON request object" (:error malformed)))
        (is (= "type-at requires file, line, and column" (:error bad-position)))
        (is (= "2" (:type disk)))
        (is (= [saved buffer saved] (mapv second (filter #(= (str entry) (first %)) @calls))))
        (is (= 4 (count @calls)))
        (is (= saved (slurp entry)))
        (is (not (.exists (io/file root ".typespec/check-cache.edn")))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest type-at-can-check-an-unsaved-source-snapshot
  (let [root (.toFile (Files/createTempDirectory "typespec-source-buffer" (make-array FileAttribute 0)))
        api (io/file root "src/api.clj")
        existing (io/file root "src/entry.clj")
        saved "(ns sample)\n(inc 1)\n"
        buffer "(ns sample (:require [overlay.api :as api]))\n(api/title)\n"
        snapshot (edits/source-snapshot (.getBytes buffer StandardCharsets/UTF_8))
        overlay (fn [file] (main/run-check root nil {::main/source-buffers {file snapshot}}))]
    (try
      (io/make-parents api)
      (spit api "(ns overlay.api)\n(defn title {:t/sig '[:-> string?]} [] \"é\")")
      (spit existing saved)
      (let [replaced (overlay "./src/entry.clj")
            info (main/type-info-at replaced "src/entry.clj" 2 1)]
        (is (= 2 (:files replaced)))
        (is (= {:file "src/entry.clj" :type "string?" :file_sha (:sha256 snapshot)}
               (select-keys info [:file :type :file_sha])))
        (is (= saved (slurp existing))))
      (let [added (overlay "src/new.clj")]
        (is (= 3 (:files added)))
        (is (= "string?" (main/type-at added "src/new.clj" 2 1)))
        (is (not (.exists (io/file root "src/new.clj")))))
      (finally (doseq [entry (reverse (file-seq root))] (io/delete-file entry true))))))

(deftest type-at-only-collects-observations-covering-the-query
  (let [root (.toFile (Files/createTempDirectory "typespec-type-query" (make-array FileAttribute 0)))
        file (io/file root "src/entry.clj")
        opts {::check/capture-refinements true ::main/capture-sources true}
        location {:file "./src/entry.clj" :row 4 :col 12}]
    (try
      (io/make-parents file)
      (spit file "(ns entry)\n(defn size [x]\n  (if (string? x)\n    (count x)\n    0))\n")
      (spit (io/file root "src/other.clj") "(ns other)\n(inc :wrong)")
      (let [full (main/run-check root nil opts)
            selected (main/run-check root nil (assoc opts ::main/type-location location))
            expected (main/type-info-at full "src/entry.clj" 4 12)]
        (is (= "string?" (:type expected)))
        (is (seq (:refinements expected)))
        (is (= expected (main/type-info-at selected (::main/type-file selected) 4 12)))
        (is (= (:diagnostics full) (:diagnostics selected)))
        (is (< 0 (count (:types selected)) (count (:types full))))
        (is (every? #(and (= "src/entry.clj" (:file %)) (check/position-covers? (:pos %) 4 12))
                    (:types selected)))
        (is (empty? (:sigs selected))))
      (finally (doseq [entry (reverse (file-seq root))] (io/delete-file entry true))))))

(deftest editor-query-checks-its-dependency-component
  (let [root (.toFile (Files/createTempDirectory "typespec-editor-component" (make-array FileAttribute 0)))
        provider (io/file root "src/provider.clj")
        target (io/file root "src/target.clj")
        other (io/file root "src/other.clj")
        source "(ns target (:require [provider :as p]))\n(p/text)\n(defn size [x]\n  (if (string? x)\n    (count x)\n    0))"
        session (#'main/session-opts {::check/capture-refinements true ::check/capture-definitions true})
        visit @#'check/check-source-file!
        query (fn [opts row col]
                (let [visited (atom [])
                      result (with-redefs-fn {#'check/check-source-file! (fn [file & args]
                                                                         (swap! visited conj (.getName (io/file (:file file))))
                                                                         (apply visit file args))}
                               #(#'main/type-at-report root [] (merge session opts) "src/target.clj" row col))]
                  [result @visited]))]
    (try
      (io/make-parents provider)
      (spit provider "(ns provider)\n(defn text {:t/sig '[:-> string?]} [] \"text\")")
      (spit target source)
      (spit other "(ns other)\n(inc :wrong)")
      (let [[hover visited] (query {} 2 2)
            [full all-visited] (with-redefs [incremental/focused-component (constantly nil)] (query {} 2 2))
            [refinement] (query {} 5 12)]
        (is (= ["provider.clj" "target.clj"] visited))
        (is (= ["other.clj" "provider.clj" "target.clj"] all-visited))
        (is (= full hover))
        (is (= ["provider/text"] (mapv :name (:definitions hover))))
        (is (= "string?" (:type refinement)))
        (is (seq (:refinements refinement)))
        (is (= ["TSP2345"] (mapv :code (:diagnostics (main/run-check root [] {})))))
        (is (= [hover all-visited] (query {:effects true} 2 2)))
        (is (= [hover all-visited] (query {:baseline "missing.edn"} 2 2)))
        (spit (io/file root "src/other.types.edn") "{:other/label string?}")
        (is (= [hover all-visited] (query {} 2 2)))
        (io/delete-file (io/file root "src/other.types.edn"))
        (spit other "(ns other)\n(defmacro anything [x] x)")
        (is (= [hover all-visited] (query {} 2 2)))
        (spit other "(ns other)\n(inc :wrong)")
        (spit target (str source "\n["))
        (is (= [(assoc hover :partial true) all-visited] (query {} 2 2))))
      (finally (doseq [entry (reverse (file-seq root))] (io/delete-file entry true))))))

(deftest large-editor-queries-publish-earlier-returns-before-recording-the-selected-file
  (let [provider (parse/parse-string "p.clj" "(ns p) (defn fields [] {:id 1})")
        siblings (mapv #(parse/parse-string (str % ".clj")
                                            (str "(ns sibling" % " (:require [p])) (get (p/fields) :id)"))
                       (range 32))
        target (parse/parse-string "target.clj" "(ns target (:require [p]))\n(get (p/fields) :id)\n(inc :bad)")
        files (into [provider] (conj siblings target))
        calls (atom [])
        run @#'check/check-files-parallel!
        query (fn [opts]
                (with-redefs-fn {#'check/check-files-parallel!
                                 (fn [prefix & more]
                                   (swap! calls conj (mapv :file prefix))
                                   (apply run prefix more))}
                  #(dissoc (check/check-files files opts) :env)))
        opts {::check/capture-definitions true ::check/capture-callables true
              ::check/type-query {:file "target.clj" :row 2 :col 17 ::check/key-completion true}}
        focused (assoc opts ::check/body-files (set (map :file files)))
        result (query focused)]
    (is (= [(mapv :file (butlast files))] @calls))
    (is (= ["TSP2345"] (mapv :code (:diagnostics result))))
    (is (= "1" (main/type-at result "target.clj" 2 1)))
    (is (seq (::check/key-sources result)))
    (is (= result (query opts)))
    (let [reference-opts (assoc-in focused [::check/type-query :col] 8)
          reference-opts (assoc reference-opts ::check/capture-references true)]
      (is (= (query reference-opts) (query (dissoc reference-opts ::check/body-files))))
      (is (= 1 (count @calls))))))

(deftest editor-observations-keep-later-declarations-and-skip-later-body-checks
  (let [root (.toFile (Files/createTempDirectory "typespec-query-prefix" (make-array FileAttribute 0)))
        client (io/file root "src/client.clj")
        provider (io/file root "src/provider.clj")
        session (#'main/session-opts {::check/capture-definitions true ::check/capture-callables true})
        visit @#'check/check-source-file!
        visited (atom [])
        query (fn []
                (reset! visited [])
                (with-redefs-fn {#'check/check-source-file!
                                 (fn [file & args]
                                   (swap! visited conj (.getName (io/file (:file file))))
                                   (apply visit file args))}
                  #(#'main/type-at-report root [] session "src/client.clj" 2 2)))]
    (try
      (io/make-parents client)
      (spit client "(ns client (:require [provider :as p]))\n(p/text)")
      (spit provider "(ns provider)\n(defn text {:t/sig '[:-> string?]} [] \"ok\")\n(inc :wrong)")
      (let [hover (query)]
        (is (= ["client.clj"] @visited))
        (is (= ["provider/text"] (mapv :name (:definitions hover))))
        (is (= "provider/text" (get-in hover [:callable :name])))
        (is (= hover (with-redefs-fn {#'main/editor-body-files (constantly nil)} query)))
        (is (= ["client.clj" "provider.clj"] @visited))
        (is (= ["TSP2345"] (mapv :code (:diagnostics (main/run-check root [] {})))))
        (spit provider "(ns provider)\n(defn text {:t/sig '[:-> int?]} [] 1)")
        (let [updated (query)]
          (is (not= (:callable hover) (:callable updated)))
          (is (= updated (with-redefs-fn {#'main/editor-body-files (constantly nil)} query)))))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest editor-hover-links-var-and-spec-declarations
  (let [root (.toFile (Files/createTempDirectory "typespec-hover-definitions" (make-array FileAttribute 0)))
        provider (io/file root "src/provider.clj")
        consumer (io/file root "src/consumer.clj")
        caller (str/join "\n" ["(ns nav.consumer (:require [nav.provider :as p] [clojure.spec.alpha :as s]))"
                               "(p/value)"
                               "(:nav.provider/title {:nav.provider/title \"text\"})"
                               "(let [value \"local\"] value)"
                               "{:nav.provider/title \"other\"}"
                               "(s/def ::item (s/keys :req [:nav.provider/title]))"
                               "':nav.provider/title"])
        query (fn [line column] {:command "type-at" :file "src/consumer.clj" :line line :column column})
        input (str/join "\n" (map json/write-str [(query 2 2) (query 3 2) (query 4 22)
                                                   (assoc (query 2 2) :file "src/unsaved.clj" :text caller)
                                                   (query 5 2) (query 6 29) (query 7 2) (query 5 21)]))]
    (try
      (io/make-parents provider)
      (spit provider "(ns nav.provider (:require [clojure.spec.alpha :as s]))\n(s/def :nav.provider/title string?)\n(defn value {:t/sig '[:-> string?]} [] \"text\")")
      (spit consumer caller)
      (let [output (with-out-str (with-in-str input (#'main/serve! root nil {})))
            [var-hover spec-hover local-hover unsaved-hover map-key spec-key quoted boundary]
            (mapv #(json/read-str % :key-fn keyword) (str/split-lines output))
            [var-site] (:definitions var-hover)
            [spec-site] (:definitions spec-hover)
            [local-site] (:definitions local-hover)]
        (is (= {:kind "var" :name "nav.provider/value" :file "src/provider.clj"}
               (select-keys var-site [:kind :name :file])))
        (is (= [3 7] (get-in var-site [:range :start])))
        (is (= {:kind "spec" :name ":nav.provider/title" :file "src/provider.clj"}
               (select-keys spec-site [:kind :name :file])))
        (is (= 2 (first (get-in spec-site [:range :start]))))
        (is (= {:kind "local" :name "value" :file "src/consumer.clj"
                :range {:start [4 7] :end [4 12] :base 1}}
               local-site))
        (is (= [var-site] (:definitions unsaved-hover)))
        (is (= (repeat 3 [spec-site]) (map :definitions [map-key spec-key quoted])))
        (is (nil? (:definitions boundary)))
        (is (not (.exists (io/file root "src/unsaved.clj")))))
      (finally (doseq [entry (reverse (file-seq root))] (io/delete-file entry true))))))

(deftest editor-hover-follows-lexical-scope
  (let [root (.toFile (Files/createTempDirectory "typespec-hover-locals" (make-array FileAttribute 0)))
        file "src/locals.clj"
        source (str/join "\n" ["(ns nav.locals)"
                               "(defn f [item]"
                               "  (let [{:keys [entry]} item"
                               "        use-entry (fn helper [entry]"
                               "                    (if entry (helper nil) entry))]"
                               "    (use-entry entry)"
                               "    (try item (catch Exception item item))))"
                               "(let [item 1] 'item)"])
        links [[3 25 "item" [2 10] [2 14]]
               [5 25 "entry" [4 31] [4 36]]
               [5 32 "helper" [4 23] [4 29]]
               [6 6 "use-entry" [4 9] [4 18]]
               [6 16 "entry" [3 17] [3 22]]
               [7 37 "item" [7 32] [7 36]]
               [8 16]]
        input (str/join "\n" (for [[line column] links]
                               (json/write-str {:command "type-at" :file file :line line
                                                :column column :text source})))]
    (try
      (let [output (with-out-str (with-in-str input (#'main/serve! root nil {})))
            responses (mapv #(json/read-str % :key-fn keyword) (str/split-lines output))]
        (is (= (count links) (count responses)))
        (doseq [[[_ _ name start end] response] (map vector links responses)]
          (is (nil? (:error response)))
          (is (= (when name [{:kind "local" :name name :file file
                              :range {:start start :end end :base 1}}])
                 (:definitions response)))))
      (finally (io/delete-file root true)))))

(deftest editor-hover-uses-complete-forms-before-a-reader-error
  (let [root (.toFile (Files/createTempDirectory "typespec-hover-reader-error" (make-array FileAttribute 0)))
        file "src/editor.clj"
        saved "(ns editor)\n(inc 1)\n(inc"
        unsaved "\n(ns editor)\n(str :x)\n{:incomplete}\n(inc"
        repaired "(ns editor)\n(inc 1)\n(str :repaired)"
        query {"command" "type-at" "file" file "line" 2 "column" 1}
        input (str/join "\n" (map json/write-str
                                   [query
                                    (assoc query "line" 3 "text" unsaved)
                                    (assoc query "line" 4 "text" unsaved)
                                    {"command" "check"}
                                    (assoc query "line" 3 "text" repaired)]))]
    (try
      (io/make-parents (io/file root file))
      (spit (io/file root file) saved)
      (let [output (with-out-str (with-in-str input (#'main/serve! root nil {:incremental true})))
            [disk buffer incomplete check complete]
            (mapv #(json/read-str % :key-fn keyword) (str/split-lines output))]
        (is (= ["2" "\":x\"" nil]
               (mapv :type [disk buffer incomplete])))
        (is (every? :partial [disk buffer incomplete]))
        (is (= (edits/text-sha unsaved) (:file_sha buffer) (:file_sha incomplete)))
        (is (= ["TSP9005"] (mapv :code (:diagnostics check))))
        (is (= 1 (:files (main/run-check root nil {::main/type-location {:file file :row 2 :col 1}}))))
        (is (not (.exists (io/file root ".typespec/check-cache.edn"))))
        (is (nil? (:partial complete)))
        (is (= (edits/text-sha repaired) (:file_sha complete))))
      (finally (doseq [entry (reverse (file-seq root))] (io/delete-file entry true))))))

(deftest editor-requests-can-overlay-multiple-source-files
  (let [root (.toFile (Files/createTempDirectory "typespec-editor-buffers" (make-array FileAttribute 0)))
        provider "src/api.clj"
        client "src/client.clj"
        saved "(ns buffers.api)\n(defn title {:t/sig '[:-> string?]} [] \"text\")"
        changed "(ns buffers.api)\n\n(defn title {:t/sig '[:-> int?]} [] 3)"
        unsaved "(ns buffers.client (:require [buffers.api :as api]))\n(inc (api/title))"
        buffers {provider changed client unsaved}
        broken (assoc buffers provider (str changed "\n(defn unfinished"))
        query {:command "type-at" :file "./src/client.clj" :line 2 :column 7}
        input (str/join "\n" (map json/write-str
                                   [(assoc query :buffers buffers)
                                    (assoc query :buffers broken)
                                    {:command "check" :buffers broken}
                                    {:command "check" :buffers buffers}
                                    {:command "check" :buffers {provider changed "./src/api.clj" saved}}
                                    {:command "check" :buffers [client unsaved]}
                                    (assoc query :text unsaved)
                                    (assoc query :line 90 :buffers buffers)
                                    (assoc query :line 90 :file "./src/api.clj")]))]
    (try
      (io/make-parents (io/file root provider))
      (spit (io/file root provider) saved)
      (spit (io/file root "typespec.edn") "{:baseline \"unused.edn\" :incremental true}")
      (let [output (with-out-str (with-in-str input (#'main/serve! root nil {})))
            [hover partial broken-check check duplicate invalid single empty-buffer empty-saved]
            (mapv #(json/read-str % :key-fn keyword) (str/split-lines output))]
        (is (= "int?" (:type hover)))
        (is (= {:name "buffers.api/title" :type "[:-> int?]"
                :range {:start [2 7] :end [2 16] :base 1}}
               (:callable hover)))
        (is (= [3 7] (get-in hover [:definitions 0 :range :start])))
        (is (= provider (get-in hover [:definitions 0 :file])))
        (is (= client (:file hover)))
        (is (= (edits/text-sha unsaved) (:file_sha hover)))
        (is (= (assoc hover :partial true) partial))
        (is (some #(= "TSP9005" (:code %)) (:diagnostics broken-check)))
        (is (empty? (:diagnostics check)))
        (is (nil? (:baseline check)))
        (is (nil? (:incremental check)))
        (is (re-find #"multiple buffers for source file" (:error duplicate)))
        (is (= "buffers must be an object mapping file names to text" (:error invalid)))
        (is (= "string?" (:type single)))
        (is (= [2 7] (get-in single [:definitions 0 :range :start])))
        (is (= {:file client :type nil :file_sha (edits/text-sha unsaved)}
               (select-keys empty-buffer [:file :type :file_sha])))
        (is (= {:file "./src/api.clj" :type nil}
               (select-keys empty-saved [:file :type :file_sha])))
        (is (= saved (slurp (io/file root provider))))
        (is (not (.exists (io/file root client))))
        (is (not (.exists (io/file root ".typespec/check-cache.edn")))))
      (finally (doseq [entry (reverse (file-seq root))] (io/delete-file entry true))))))

(deftest editor-reports-callable-signatures-at-call-heads
  (let [root (.toFile (Files/createTempDirectory "typespec-callable" (make-array FileAttribute 0)))
        file (io/file root "src/sample.clj")
        opts (#'main/session-opts {::check/capture-callables true})
        query #(#'main/type-at-report root [] opts "src/sample.clj" %1 %2)]
    (try
      (io/make-parents file)
      (spit file (str "(ns sample)\n"
                      "(defn id {:t/sig '(t/all [a] [a :-> a])} [x] x)\n"
                      "(id \"draft\")\n"
                      "(let [f (fn [^String x] (str x))] (f \"draft\"))\n"
                      "(inc 41)"))
      (let [{:keys [type callable]} (query 3 2)]
        (is (= "\"draft\"" type))
        (is (= {:name "sample/id" :type "(t/all [a] [a :-> a])"
                :range {:start [3 2] :end [3 4] :base 1}}
               callable))
        (is (nil? (:callable (query 3 4))))
        (is (nil? (:callable (query 3 6))))
        (is (= ["f" "[String :-> string?]"] ((juxt :name :type) (:callable (query 4 36)))))
        (is (= "clojure.core/inc" (get-in (query 5 2) [:callable :name]))))
      (finally (doseq [entry (reverse (file-seq root))] (io/delete-file entry true))))))

(defn- lsp-frame [^String text]
  (str "Content-Length: " (alength (.getBytes text StandardCharsets/UTF_8)) "\r\n\r\n" text))

(deftest language-server-completes-observed-map-keys-in-open-buffers
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-keys" (make-array FileAttribute 0))))
        api (io/file root "src/api.clj")
        uri (str (.toUri (.toPath (io/file root "src/example.clj"))))
        samples ["(defn f {:t/sig '[::a/user :-> any?]} [u] (:| u))"
                 "(defn f {:t/sig '[::a/state :-> any?]} [s] (get-in s [:user :|]))"
                 "(defn f {:t/sig '[::a/state :-> any?]} [s] (get s ::a/|))"
                 "(let [m {:id 42}] (get m :|"
                 "(str \"😀\" (get {:name 1 :id 2} :n|a))"
                 "(get (if test {:x 1} {:y 2}) :|)"
                 "(defn f [x] (:| x))" "(get 1 :|)" "(get {:id 2} :zz|)"
                 "(let [get str] (get {:a 1} :|))" "'(:| {:id 1})" "(get {:a 1} \":|\")"
                 "; (get {:a 1} :|)" "(get {:new 1} :|)"
                 "(assoc {:id 1} :|"
                 "(assoc {:id 1} :new 2 :| 4)"
                 "(update {:id 1} :|"
                 "(assoc-in {:nested {:id 1}} [:nested :|"
                 "(update-in {:nested {:id 1}} [:nested :|] inc)"
                 "(dissoc {:id 1} :|)"
                 "(select-keys {:id 1} [:|])"
                 "(contains? {:id 1} :|)"
                 "(find {:id 1} :|)"
                 "(let [assoc str] (assoc {:id 1} :| 2))"
                 "(assoc {:id 1} :x :|)"
                 "(assoc-in {:id 1} [:missing :|] 1)"
                 "(-> {:id 1} (assoc :| 2))"
                 "(defn f {:t/sig '[::a/state :-> any?]} [m] (update-in m [:user :|"
                 "(select-keys {:id 1} [[:|]])"
                 "(defn f {:t/sig '[::a/user :-> any?]} [{:keys [|]}] nil)"
                 "(defn f {:t/sig '[::a/state :-> any?]} [{::a/keys [|]}] nil)"
                 "(defn f {:t/sig '[::a/state :-> any?]} [{:keys [api/|]}] nil)"
                 "(let [{:keys [id |]} {:id 1 :name 2}] nil)"
                 "(let [{:keys [|] :as id} {:id 1 :name 2}] nil)"
                 "(let [{{:keys [|]} :user} {:user {:name 2}}] nil)"
                 "(str \"😀\" (let [{:keys [n|am]} {:name 1 :nest 2}] nil))"
                 "(let [{:keys [|]} (if test {:x 1} {:y 2})] nil)"
                 "(let [{:keys [|]} {:nil 1 :false 2 :true 3 :9 4 :ok 5}] nil)"
                 "(let [{:keys [|]} unknown] nil)"
                 "'(let [{:keys [|]} {:id 1}] nil)"
                 "(vector {:keys [|]})"
                 "(let [{:strs [|]} {:id 1}] nil)"
                 "(let [{:strs [|]} {\"id\" 1 :key 2 'sym 3}] nil)"
                 "(let [{:syms [|]} {\"id\" 1 :key 2 'sym 3}] nil)"
                 "(let [{:syms [api/|]} {'api/name 1 'other/id 2}] nil)"
                 "(let [{::a/syms [|]} {'api/name 1 'other/id 2}] nil)"
                 "(let [{:keys [id] :strs [|]} {:id 1 \"id\" 2 \"name\" 3}] nil)"
                 "(let [{:strs [|]} {\"api/id\" 0 \"first name\" 1 \"false\" 2 \"x\" 3}] nil)"
                 "(let [{:syms [|]} {\"name\" 1 :id 2}] nil)"
                 "(str \"😀\" (let [{:strs [n|am]} {\"name\" 1}] nil))"
                 "(let [{:strs [|]} (if test {\"a\" 1} {\"b\" 2})] nil)"
                 "(let [{:syms [|] :as id} {'id 1 'name 2}] nil)"
                 "(let [{:keys [|]} {\"id\" 1 'name 2 :key 3}] nil)"
                 "(let [{:strs [id & |]} {\"id\" 1 \"name\" 2}] nil)"
                 "(get {\"id\" 1 :kw 2 'sym 3} \"|\")"
                 "(str \"😀\" (get {\"display name\" 1} \"display |na\"))"
                 "(get-in {\"obj\" {\"name\" 1}} [\"obj\" \"n|\"])"
                 "(assoc {\"id\" 1} \"i|\" 2)"
                 "(update {\"id\" 1} \"i|\" inc)"
                 "(select-keys {\"id\" 1} [\"|\"])"
                 "(get {\"a\\\"b\" 1 \"a\\\\b\" 2} \"a|\")"
                 "(get {\"id\" 1} \"x|\")"
                 "(get {\"id\" 1} :unknown \"|\")"
                 "(let [get str] (get {\"id\" 1} \"|\"))"
                 "'(get {\"id\" 1} \"|\")"
                 "(get {\"id\" 1} #\"|\")"
                 "; (get {\"id\" 1} \"|\")"
                 "(get {\"str\" 1 :id 2} :|)"
                 "(let [{:keys [|]} {:id 1}]"]
        messages (concat
                  [{:id "init" :method "initialize" :params {:capabilities {}}}
                   {:method "textDocument/didOpen" :params {:textDocument {:uri uri :version 0 :text ""}}}]
                  (mapcat (fn [i sample]
                            [{:method "textDocument/didChange"
                              :params {:textDocument {:uri uri :version (inc i)}
                                       :contentChanges [{:text (str "(ns example (:require [api :as a]))\r\n"
                                                                    (str/replace sample "|" ""))}]}}
                             {:id i :method "textDocument/completion"
                              :params {:textDocument {:uri uri} :position {:line 1 :character (str/index-of sample "|")}}}])
                          (range) samples)
                  [{:id "diag" :method "textDocument/diagnostic" :params {:textDocument {:uri uri}}}
                   {:id "end" :method "shutdown"} {:method "exit"}])
        wire (apply str (map #(lsp-frame (json/write-str (assoc % :jsonrpc "2.0"))) messages))
        input (ByteArrayInputStream. (.getBytes wire StandardCharsets/UTF_8))
        output (ByteArrayOutputStream.)]
    (try
      (io/make-parents api)
      (spit api "(ns api (:require [clojure.spec.alpha :as s]))
(s/def ::id int?)
(s/def ::name string?)
(s/def ::user (s/keys :req-un [::id] :opt-un [::name]))
(s/def ::state (s/keys :req-un [::user] :req [::id]))")
      (is (= 0 (#'main/lsp! (str root) nil {} true input output)))
      (let [replies (into {} (map (fn [frame]
                                    (let [reply (json/read-str frame :key-fn keyword)]
                                      (is (contains? reply :result) (pr-str reply))
                                      [(:id reply) (:result reply)])))
                          (rest (str/split (.toString output StandardCharsets/UTF_8) #"Content-Length: \d+\r\n\r\n")))
            labels #(mapv :label (replies %))
            start (str/index-of (samples 4) ":n|")]
        (is (= {} (get-in replies ["init" :capabilities :completionProvider])))
        (is (= [":id" ":name"] (labels 0) (labels 1)))
        (is (= ["required · int?" "optional · string?"] (mapv :detail (replies 0))))
        (is (= ["::a/id"] (labels 2)))
        (is (= [":id"] (labels 3)))
        (is (= [":name"] (labels 4)))
        (is (= {:newText ":name" :range {:start {:line 1 :character start} :end {:line 1 :character (+ start 3)}}}
               (get-in replies [4 0 :textEdit])))
        (is (= [":x" ":y"] (labels 5)))
        (is (every? #(str/starts-with? (:detail %) "optional") (replies 5)))
        (doseq [i (range 6 13)] (is (empty? (replies i)) (samples i)))
        (is (= [":new"] (labels 13)))
        (doseq [i (conj (vec (range 14 23)) 26)]
          (is (= [":id"] (labels i)) (samples i)))
        (is (= [":id" ":name"] (labels 27)))
        (doseq [i [23 24 25 28 38 39 40 41]] (is (empty? (replies i)) (samples i)))
        (is (= ["id" "name"] (labels 29)))
        (is (= ["required · int?" "optional · string?"] (mapv :detail (replies 29))))
        (is (= ["id"] (labels 30) (labels 42) (labels 54) (labels 57) (labels 58) (labels 59) (labels 68)))
        (is (= ["display name"] (labels 55)))
        (let [start (str/index-of (samples 55) "display |")]
          (is (= {:newText "display name"
                  :range {:start {:line 1 :character start} :end {:line 1 :character (+ start 10)}}}
                 (get-in replies [55 0 :textEdit]))))
        (is (= ["name"] (labels 56)))
        (is (= ["a\\\"b" "a\\\\b"] (labels 60)))
        (doseq [i (range 61 67)] (is (empty? (labels i)) (samples i)))
        (is (= [":id"] (labels 67)))
        (is (empty? (labels 53)))
        (is (= ["sym"] (labels 43)))
        (is (= ["api/name"] (labels 44)))
        (is (= ["name"] (labels 45) (labels 46) (labels 49) (labels 51)))
        (is (= ["x"] (labels 47)))
        (is (empty? (labels 48)))
        (is (= ["a" "b"] (labels 50)))
        (is (every? #(str/starts-with? (:detail %) "optional") (replies 50)))
        (is (= ["key"] (labels 52)))
        (let [start (str/index-of (samples 49) "n|am")]
          (is (= {:newText "name" :range {:start {:line 1 :character start} :end {:line 1 :character (+ start 3)}}}
                 (get-in replies [49 0 :textEdit]))))
        (is (= ["api/id"] (labels 31)))
        (is (= ["name"] (labels 32) (labels 33) (labels 34)))
        (is (= ["name" "nest"] (labels 35)))
        (let [start (str/index-of (samples 35) "n|am")]
          (is (= {:newText "name" :range {:start {:line 1 :character start} :end {:line 1 :character (+ start 3)}}}
                 (get-in replies [35 0 :textEdit]))))
        (is (= ["x" "y"] (labels 36)))
        (is (every? #(str/starts-with? (:detail %) "optional") (replies 36)))
        (is (= ["ok"] (labels 37)))
        (is (= ["TSP9005"] (mapv :code (get-in replies ["diag" :items])))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest language-server-signature-help-selects-the-typed-call-and-parameter
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-signature" (make-array FileAttribute 0))))
        uri (str (.toUri (.toPath (io/file root "src/example.clj"))))
        samples ["(subs \"😀\" 1 |2)" "(subs \"abc\" |)" "(subs \"abc\" (inc |2))"
                 "(-> \"abc\" (subs |1))" "(->> 1 (subs \"abc\" |0))"
                 "(str 1 2 |3)" "(let [f (fn [^String x] (str x))] (f |\"x\"))"
                 "'(inc |1)" "(inc 1)|" "(no-signature |)" "(inc |1)\n(defn unfinished"]
        source (str "(ns example)\n" (str/join "\n" (map #(str/replace % "|" "") samples)))
        run (fn [offsets?]
              (let [options {:signatureHelp {:signatureInformation {:parameterInformation {:labelOffsetSupport offsets?}}}}
                    messages (concat [{:id "init" :method "initialize" :params {:capabilities {:textDocument options}}}
                                      {:method "textDocument/didOpen" :params {:textDocument {:uri uri :version 1 :text source}}}]
                                     (map-indexed
                                      (fn [i text]
                                        {:id i :method "textDocument/signatureHelp"
                                         :params {:textDocument {:uri uri}
                                                  :position {:line (inc i) :character (str/index-of text "|")}}})
                                      samples)
                                     [{:id "end" :method "shutdown"} {:method "exit"}])
                    wire (apply str (map #(lsp-frame (json/write-str (assoc % :jsonrpc "2.0"))) messages))
                    input (ByteArrayInputStream. (.getBytes wire StandardCharsets/UTF_8))
                    output (ByteArrayOutputStream.)]
                (is (= 0 (#'main/lsp! (str root) nil {} true input output)))
                (into {} (map (fn [frame]
                                (let [reply (json/read-str frame :key-fn keyword)]
                                  (is (contains? reply :result) (pr-str reply))
                                  [(:id reply) (:result reply)])))
                      (rest (str/split (.toString output StandardCharsets/UTF_8) #"Content-Length: \d+\r\n\r\n")))))]
    (try
      (let [reports (run true)
            signature (fn [i] (get-in reports [i :signatures (get-in reports [i :activeSignature])]))]
        (is (= {} (get-in reports ["init" :capabilities :signatureHelpProvider])))
        (is (= [1 0 0 1] (mapv #(get-in reports [% :activeSignature]) [0 1 3 4])))
        (is (= [2 1 0 1 1 0] (mapv #(get-in reports [% :activeParameter]) (range 6))))
        (is (= [2 1 0 1 1 0] (mapv #(:activeParameter (signature %)) (range 6))))
        (is (= ["string?" "int?" "int?"]
               (mapv (fn [{[start end] :label}] (subs (:label (signature 0)) start end))
                     (:parameters (signature 0)))))
        (is (= ["string?" "int?" "int?"] (mapv :label (get-in (run false) [0 :signatures 1 :parameters]))))
        (is (str/starts-with? (:label (signature 2)) "clojure.core/inc "))
        (is (str/starts-with? (:label (signature 6)) "f [String "))
        (is (every? nil? (map reports [7 8 9])))
        (is (= (signature 2) (signature 10))))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest language-server-shows-binding-types-in-the-visible-range
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-inlay" (make-array FileAttribute 0))))
        file (io/file root "src/client.clj")
        doc {:uri (str (.toUri (.toPath file)))}
        text "(ns client)
(defn example {:t/sig '[int? :-> int?]} [x]
  (let [s \"😀\" n (inc x)
        {:keys [id]} {:id 1}
        [a b] [\"abc\" 2]
        ^String hinted \"v\" _ 1]
    n))
(defn untyped [u] (let [v u] v))"
        request (fn [id [l c] [r d]]
                  {:method "textDocument/inlayHint" :id id
                   :params {:textDocument doc :range {:start {:line l :character c}
                                                      :end {:line r :character d}}}})
        messages [{:id "init" :method "initialize" :params {:capabilities {}}}
                  {:method "textDocument/didOpen" :params {:textDocument (assoc doc :version 1 :text text)}}
                  (request 1 [0 0] [8 0])
                  (request 2 [2 9] [2 16])
                  (request 3 [2 16] [2 16])
                  (request 4 [3 0] [2 0])
                  {:method "textDocument/didChange"
                   :params {:textDocument (assoc doc :version 2)
                            :contentChanges [{:text (str/replace text "(inc x)" "(str x)")}]}}
                  (request 5 [2 16] [3 0])
                  {:method "textDocument/didClose" :params {:textDocument doc}}
                  (request 6 [0 0] [8 0])
                  {:id "end" :method "shutdown"} {:method "exit"}]
        wire (apply str (map #(lsp-frame (json/write-str (assoc % :jsonrpc "2.0"))) messages))
        input (ByteArrayInputStream. (.getBytes wire StandardCharsets/UTF_8))
        output (ByteArrayOutputStream.)]
    (try
      (io/make-parents file)
      (spit file "(ns client)")
      (is (zero? (#'main/lsp! (str root) nil {} true input output)))
      (let [turns (into {} (map #(let [response (json/read-str % :key-fn keyword)] [(:id response) response]))
                        (rest (str/split (.toString output StandardCharsets/UTF_8) #"Content-Length: \d+\r\n\r\n")))
            all (:result (turns 1))]
        (is (= {} (get-in turns ["init" :result :capabilities :inlayHintProvider])))
        (is (= [[1 42] [2 9] [2 16] [3 18] [4 10] [4 12]]
               (mapv (comp (juxt :line :character) :position) all)))
        (is (every? #(= 1 (:kind %)) all))
        (is (= [": int?" ": string?" ": int?" ": int?" ": string?" ": int?"] (mapv :label all)))
        (is (= [(second all)] (:result (turns 2))))
        (is (= [] (:result (turns 3)) (:result (turns 6))))
        (is (= -32602 (get-in turns [4 :error :code])))
        (is (= [(assoc (nth all 2) :label ": string?")] (:result (turns 5)))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest hover-reuses-a-bounded-document-and-invalidates-on-edits
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-hover" (make-array FileAttribute 0))))
        provider (io/file root "src/provider.clj")
        file (.getCanonicalPath (io/file root "src/client.clj"))
        cache (atom nil)
        session (#'main/session-opts {::main/capture-sources true ::main/document-cache cache})
        source "(ns client (:require [provider :as p]))\n(inc (p/result))"
        query (fn [text col]
                (let [buffer (edits/source-snapshot (.getBytes ^String text StandardCharsets/UTF_8))]
                  (#'main/editor-hover session root [] {file buffer} file 2 col)))
        checks (atom 0)
        cp (atom ["a"])
        check-files check/check-files]
    (try
      (io/make-parents provider)
      (spit provider "(ns provider) (defn result [] 1)")
      (with-redefs-fn {#'check/check-files (fn [files opts] (swap! checks inc) (check-files files opts))
                       #'incremental/cache-classloader? (constantly true)
                       #'incremental/classpath-inputs (fn [] @cp)}
        (fn []
          (is (= "int?" (:type (query source 1))))
          (is (= "provider/result" (get-in (query source 7) [:callable :name])))
          (is (= "int?" (:type (query source 6))))
          (is (= 1 @checks))
          (is (= #{::main/hover-labels ::main/inlay-hints ::check/highlights} (set (keys (:report @cache)))))
          (let [{:keys [expressions callables]} (get-in @cache [:report ::main/hover-labels])]
            (is (seq callables))
            (is (every? #(and (string? (:label %)) (= #{:label :pos} (set (keys %)))) expressions))
            (is (every? #(= #{:label :name :pos :signature} (set (keys %))) callables)))
          (spit provider "(ns provider) (defn result [] \"new\")")
          (is (= "string?" (:type (query source 6))))
          (is (= 2 @checks))
          (is (= "string?" (:type (query (str/replace source "inc" "str") 1))))
          (is (= 3 @checks))
          (reset! cp ["b"])
          (query source 7)
          (is (= 4 @checks))
          (is (nil? (#'main/hover-labels {:types (vec (repeat 8193 {}))})))
          (is (nil? (#'main/hover-labels {:types [{:type {:t :lit :val (str/join (repeat 524289 "x"))}}]})))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest inlay-hints-cache-only-display-data-and-revalidate-siblings
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-inlay-cache" (make-array FileAttribute 0))))
        provider (io/file root "src/provider.clj")
        file (.getCanonicalPath (io/file root "src/client.clj"))
        cache (atom nil)
        source "(ns client (:require [provider :as p]))\n(let [value (p/result)] value)"
        buffer (edits/source-snapshot (.getBytes ^String source StandardCharsets/UTF_8))
        opts (#'main/session-opts {::main/document-cache cache ::main/source-buffers {file buffer}})
        query #(::main/inlay-hints (#'main/editor-document root [] opts file))
        checks (atom 0)
        check-files check/check-files]
    (try
      (io/make-parents provider)
      (spit provider "(ns provider) (defn result [] 1)")
      (with-redefs-fn {#'check/check-files (fn [files opts] (swap! checks inc) (check-files files opts))
                       #'incremental/cache-classloader? (constantly true)
                       #'incremental/classpath-inputs (constantly ["a"])}
        (fn []
          (let [expected [{:at [2 12] :type "int?"}]]
            (is (= expected (query) (query)))
            (is (= 1 @checks))
            (is (= expected (get-in @cache [:report ::main/inlay-hints]))))
          (spit provider "(ns provider) (defn result [] \"text\")")
          (is (= [{:at [2 12] :type "string?"}] (query)))
          (is (= 2 @checks))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest completion-reuses-only-the-fields-for-a-stable-receiver-and-project
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-key-cache" (make-array FileAttribute 0))))
        provider (io/file root "src/provider.clj")
        file (.getCanonicalPath (io/file root "src/client.clj"))
        cache (atom nil)
        session (#'main/session-opts {::main/capture-sources true ::main/completion-cache cache})
        query (fn [key]
                (let [text (str "(ns client (:require [provider :as p]))\n(get (p/result) " key ")")
                      buffer (edits/source-snapshot (.getBytes ^String text StandardCharsets/UTF_8))]
                  (#'main/editor-key-completion session root [] {file buffer} file 2
                                                (inc (+ (count "(get (p/result) ") (count key))))))
        checks (atom 0)
        cp (atom ["a"])
        check-files check/check-files]
    (try
      (io/make-parents provider)
      (spit provider "(ns provider) (defn result [] {:id 1 :name 2})")
      (with-redefs-fn {#'check/check-files (fn [files opts] (swap! checks inc) (check-files files opts))
                       #'incremental/cache-classloader? (constantly true)
                       #'incremental/classpath-inputs (fn [] @cp)}
        (fn []
          (let [all (query ":")
                selected (query ":n")]
            (is (= [":id" ":name"] (mapv :label all)))
            (is (= [":name"] (mapv :label selected)))
            (is (= [17 18] (mapv #(get-in % [0 :textEdit :range :end :character]) [all selected])))
            (is (= 1 @checks))
            (is (= #{::main/completion-fields} (set (keys (:report @cache)))))
            (is (every? (fn [[k v]] (and (keyword? k) (string? v))) (get-in @cache [:report ::main/completion-fields])))
            (is (nil? (get @(::main/parsed-sources session) file))))
          (spit provider "(ns provider) (defn result [] {:note true})")
          (is (= [":note"] (mapv :label (query ":n"))))
          (is (= 2 @checks))
          (reset! cp ["b"])
          (is (empty? (query ":na")))
          (is (= 3 @checks))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest signature-pulls-share-document-labels-across-heads-and-revalidate-inputs
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-sig-cache" (make-array FileAttribute 0))))
        provider (io/file root "src/provider.clj")
        file (.getCanonicalPath (io/file root "src/client.clj"))
        cache (atom nil)
        session (#'main/session-opts {::main/capture-sources true ::main/document-cache cache ::main/signature-cache (atom nil)})
        source "(ns client (:require [provider :as p]))\n(p/f 1 2)\n(subs \"x\" 0)"
        query (fn [text row col offsets?]
                (#'main/editor-signature session root [] {file (edits/source-snapshot
                                                                (.getBytes ^String text StandardCharsets/UTF_8))}
                                         file row col offsets?))
        checks (atom 0)
        cp (atom ["a"])
        check-files check/check-files]
    (try
      (io/make-parents provider)
      (spit provider "(ns provider) (defn f {:t/sig '[int? int? :-> int?]} [x y] (+ x y))")
      (with-redefs-fn {#'check/check-files (fn [files opts] (swap! checks inc) (check-files files opts))
                       #'incremental/cache-classloader? (constantly true)
                       #'incremental/classpath-inputs (fn [] @cp)}
        (fn []
          (let [first-param (query source 2 6 false)
                second-param (query source 2 8 true)]
            (is (= [0 1] (mapv :activeParameter [first-param second-param])))
            (is (= "int?" (get-in first-param [:signatures 0 :parameters 0 :label])))
            (is (vector? (get-in second-param [:signatures 0 :parameters 0 :label])))
            (is (= 1 @checks))
            (is (= ["int?" "int?"] (get-in @cache [:report ::main/hover-labels :callables 0 :signature :arities 0 :params])))
            (is (= "int?" (:type (#'main/editor-hover session root []
                                                     {file (edits/source-snapshot (.getBytes ^String source StandardCharsets/UTF_8))}
                                                     file 2 1)))))
          (is (str/starts-with? (get-in (query source 3 7 false) [:signatures 0 :label]) "clojure.core/subs "))
          (is (= 1 @checks))
          (query source 2 6 false)
          (spit provider "(ns provider) (defn f {:t/sig '[string? int? :-> string?]} [x y] x)")
          (is (= "string?" (get-in (query source 2 6 false) [:signatures 0 :parameters 0 :label])))
          (is (= 2 @checks))
          (reset! cp ["b"])
          (query source 2 6 false)
          (query (str source "\n; edit") 2 6 false)
          (is (= 4 @checks))
          (spit provider "(ns provider) (")
          (dotimes [_ 2] (query source 2 6 false))
          (is (= 6 @checks))
          (let [large (str source "\n;" (apply str (repeat 65536 "x")))]
            (spit provider "(ns provider) (defn f {:t/sig '[int? int? :-> int?]} [x y] x)")
            (is (= 0 (:activeParameter (query large 2 6 false))))
            (is (= 1 (:activeParameter (query large 2 8 true))))
            (is (= 7 @checks)))))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest signature-recovery-never-repairs-the-buffer-used-for-diagnostics
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-lsp-unfinished" (make-array FileAttribute 0))))
        file (.getCanonicalPath (io/file root "src/example.clj"))
        session (#'main/session-opts {::main/capture-sources true})
        snapshot (fn [text] (edits/source-snapshot (.getBytes ^String text StandardCharsets/UTF_8)))
        query (fn [text]
                (let [lines (str/split text #"\n" -1)]
                  (#'main/editor-signature session root nil {file (snapshot text)} file
                                           (count lines) (inc (count (last lines))) true)))
        open "(ns example)\n(let [s \"😀)]\\\"\" c \\) r #\"[)]\"] ; }\n  (subs s 0 "]
    (try
      (let [result (query open)]
        (is (= 1 (:activeSignature result)))
        (is (= 2 (:activeParameter result)))
        (is (nil? (get @(::main/parsed-sources session) file)))
        (is (= ["TSP9005"] (mapv :code (:diagnostics (main/run-check root nil
                                                       (assoc session ::main/source-buffers {file (snapshot open)}))))))
        (is (= result (query open))))
      (doseq [text ["(inc ]" "(inc \"unterminated" "(inc ; comment" "(inc \\" "(inc {:odd"
                    (str (apply str (repeat 65 "(do ")) "(inc ")]]
        (is (nil? (query text)) text))
      (is (= 0 (:activeParameter (query "(let [x (inc "))))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest language-server-hover-shows-optional-evidence-and-partial-analysis
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-lsp-evidence" (make-array FileAttribute 0))))
        file (io/file root "src/sample.clj")
        uri (str (.toUri (.toPath file)))
        source (str "(ns evidence.sample)\n(defn answer [x]\n  (if (string? x)\n    x\n    nil))\n"
                    "(defn promise? {:t/guard '{:type string? :mode :trusted}} [x] (boolean x))\n"
                    "(defn trusted [x] (if (promise? x) x nil))\n")
        at {:textDocument {:uri uri} :position {:line 3 :character 4}}
        hover {:id "hover" :method "textDocument/hover" :params at}
        trusted-hover (-> hover (assoc :id "trusted") (assoc-in [:params :position] {:line 6 :character 35}))
        definition {:id "definition" :method "textDocument/definition" :params at}
        open {:method "textDocument/didOpen"
              :params {:textDocument {:uri uri :version 1 :text (str source "(defn unfinished")}}}
        check (fn [opt-in?]
                (let [messages [(cond-> {:id "init" :method "initialize"}
                                  opt-in? (assoc :params {:initializationOptions {:hoverRefinements true}}))
                                hover trusted-hover definition open (assoc hover :id "partial")
                                {:id "shutdown" :method "shutdown"} {:method "exit"}]
                      wire (apply str (map #(lsp-frame (json/write-str (assoc % :jsonrpc "2.0"))) messages))
                      input (ByteArrayInputStream. (.getBytes wire StandardCharsets/UTF_8))
                      output (ByteArrayOutputStream.)]
                  (is (= 0 (#'main/lsp! (str root) nil {} true input output)))
                  (into {} (map (juxt :id :result))
                        (map #(json/read-str % :key-fn keyword)
                             (rest (str/split (.toString output StandardCharsets/UTF_8) #"Content-Length: \d+\r\n\r\n"))))))]
    (try
      (io/make-parents file)
      (spit file source)
      (let [ordinary (check false)
            detailed (check true)
            text #(get-in %1 [%2 :contents :value])
            expected "string?\n\nNarrowed by clojure.core/string? on the truthy branch at line 3"]
        (is (= "string?" (text ordinary "hover")))
        (is (= expected (text detailed "hover")))
        (is (= "string?" (text ordinary "trusted")))
        (is (= "string?\n\nTrusted narrowing by evidence.sample/promise? on the truthy branch at line 7"
               (text detailed "trusted")))
        (is (= "string?\n\nPartial project analysis" (text ordinary "partial")))
        (is (= (str expected "\n\nPartial project analysis") (text detailed "partial")))
        (is (= (get ordinary "definition") (get detailed "definition")))
        (is (= {:line 1 :character 14} (get-in detailed ["definition" 0 :range :start]))))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest language-server-outlines-the-current-document
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-symbols" (make-array FileAttribute 0))))
        file (io/file root "src/sample.cljc")
        uri (str (.toUri (.toPath file)))
        declarations "(def banner \"🐈\") (defn title [] \"new\")"
        buffer (str "(ns sample (:require [clojure.spec.alpha :as s]))\n" declarations "\n"
                    "(defprotocol Tag (label [x]))\n"
                    "(defrecord Entry [id ^String tag])\n"
                    "(s/def ::title string?)\n"
                    "#?(:cljs (defn hidden []) :clj (defn chosen [] 1))\n[")
        point {:textDocument {:uri uri}}
        ask (fn [hierarchical?]
              (let [messages [{:method "initialize" :id 1
                               :params {:capabilities {:textDocument {:documentSymbol {:hierarchicalDocumentSymbolSupport hierarchical?}}}}}
                              {:method "textDocument/didOpen"
                               :params {:textDocument {:uri uri :version 1 :text buffer}}}
                              {:method "textDocument/documentSymbol" :id 2 :params point}
                              {:method "workspace/symbol" :id 5 :params {:query "SAMPLE/title"}}
                              {:method "textDocument/didClose" :params point}
                              {:method "textDocument/documentSymbol" :id 3 :params point}
                              {:method "shutdown" :id 4} {:method "exit"}]
                    wire (apply str (map #(lsp-frame (json/write-str (assoc % :jsonrpc "2.0"))) messages))
                    input (ByteArrayInputStream. (.getBytes wire StandardCharsets/UTF_8))
                    output (ByteArrayOutputStream.)]
                (with-redefs [check/check-files (fn [& _] (throw (ex-info "outline checked the project" {})))]
                  (is (= 0 (#'main/lsp! (str root) [] {} true input output))))
                (mapv #(json/read-str % :key-fn keyword)
                      (rest (str/split (.toString output StandardCharsets/UTF_8) #"Content-Length: \d+\r\n\r\n")))))]
    (try
      (io/make-parents file)
      (spit file "(ns sample)\n(defn saved [] {})")
      (let [[init symbols matches saved] (ask true)
            entries (:result symbols)
            [title protocol record] (drop 2 entries)
            [_ flat] (ask false)]
        (is (true? (get-in init [:result :capabilities :documentSymbolProvider])))
        (is (true? (get-in init [:result :capabilities :workspaceSymbolProvider])))
        (is (= ["sample" "banner" "title" "Tag" "Entry" ":sample/title" "chosen"] (mapv :name entries)))
        (is (= [3 13 12 11 5 14 12] (mapv :kind entries)))
        (is (= {:line 1 :character (.indexOf ^String declarations "title")} (get-in title [:selectionRange :start])))
        (is (= ["label"] (mapv :name (:children protocol))))
        (is (= ["id" "tag"] (mapv :name (:children record))))
        (is (= ["sample" "saved"] (mapv :name (:result saved))))
        (is (= ["title" ":sample/title"] (mapv :name (:result matches))))
        (is (= {:uri uri :range (:selectionRange title)} (get-in matches [:result 0 :location])))
        (is (= ["sample" "banner" "title" "Tag" "label" "Entry" "id" "tag" ":sample/title" "chosen"]
               (mapv :name (:result flat))))
        (is (= {:name "label" :kind 6 :containerName "Tag"
                :location {:uri uri :range (get-in protocol [:children 0 :selectionRange])}}
               (get-in flat [:result 4]))))
      (finally (doseq [entry (reverse (file-seq root))] (io/delete-file entry true))))))

(deftest workspace-symbol-search-uses-exact-file-and-buffer-contents
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-workspace-symbols" (make-array FileAttribute 0))))
        source (io/file root "code/api.clj")
        ignored (io/file root "src/ignored.clj")
        virtual (io/file root "code/draft.cljc")
        session (#'main/session-opts {})
        search #(#'main/workspace-symbols session root [] %1 %2)]
    (try
      (io/make-parents source)
      (io/make-parents ignored)
      (spit (io/file root "typespec.edn") "{:paths [\"code\"]}")
      (spit source "(ns catalog.api)\n(defn red [] 1)")
      (spit ignored "(ns ignored)\n(defn red [] 2)")
      (is (= ["red"] (mapv :name (search {} "red"))))
      (let [timestamp (.lastModified source)]
        (spit source "(ns catalog.api)\n(defn blu [] 1)")
        (is (.setLastModified source timestamp)))
      (is (empty? (search {} "red")))
      (is (= ["blu"] (mapv :name (search {} "CATALOG.API/blu"))))
      (let [buffer (edits/source-snapshot (.getBytes "(ns catalog.draft)\n(defrecord Entry [count])" StandardCharsets/UTF_8))
            [field] (search {(str virtual) buffer} "draft entry count")]
        (is (= {:name "count" :container "catalog.draft/Entry" :file (str virtual) :kind :field}
               (select-keys field [:name :container :file :kind]))))
      (finally (doseq [entry (reverse (file-seq root))] (io/delete-file entry true))))))

(deftest language-server-uses-open-documents-and-utf16-positions
  (let [root (.toFile (Files/createTempDirectory "typespec lsp project " (make-array FileAttribute 0)))
        provider (io/file root "src/api.clj")
        client (io/file root "src/client.clj")
        uri #(str (.toUri (.toPath (io/file %))))
        provider-uri (uri provider)
        client-uri (uri client)
        saved "(ns lsp.api)\n(defn title {:t/sig '[:-> string?]} [] \"text\")"
        declaration "(defn title {:t/sig '[:-> int?]} [] (do \"🐈\" 3))"
        edited (str "(ns lsp.api)\r\n\r\n" declaration)
        updated-declaration (str/replace declaration "int?" "keyword?")
        type-column (.indexOf ^String declaration "int?")
        value-column (.indexOf ^String updated-declaration "3")
        line "(do \"🐈\" (inc (a/title)))"
        cursor (.indexOf ^String line "a/title")
        buffer (str "(ns lsp.client (:require [lsp.api :as a]))\n" line)
        point {:textDocument {:uri client-uri} :position {:line 1 :character cursor}}
        request (fn [id method params] {:id id :method method :params params})
        open (fn [uri text] {:method "textDocument/didOpen"
                             :params {:textDocument {:uri uri :version 1 :text text}}})
        change (fn [version & contents]
                 {:method "textDocument/didChange" :params {:textDocument {:uri provider-uri :version version}
                                                            :contentChanges (vec contents)}})
        splice (fn [line start end text]
                 {:range {:start {:line line :character start}
                          :end {:line line :character end}}
                  :text text})
        split-surrogate (inc (.indexOf ^String declaration "🐈"))
        messages [(request "before" "textDocument/hover" point)
                  (request "init" "initialize" {:workspaceFolders [{:uri (uri root) :name "project"}]})
                  (open provider-uri edited)
                  (open client-uri buffer)
                  (request "hover" "textDocument/hover" point)
                  (request "expression" "textDocument/hover" (update-in point [:position :character] dec))
                  (request "definition" "textDocument/definition" point)
                  (request "clean" "textDocument/diagnostic" {:textDocument {:uri client-uri}})
                  (change 3 (splice 1 80 80 "; a new line\r\n")
                          (splice 3 type-column (+ type-column 4) "keyword?")
                          (splice 3 value-column (inc value-column) ":name"))
                  (change 4 {:text edited} (splice 2 split-surrogate split-surrogate "invalid"))
                  (change 2 {:text edited})
                  (request "dirty" "textDocument/diagnostic" {:textDocument {:uri client-uri}})
                  (request "changed" "textDocument/hover" point)
                  {:method "textDocument/didClose" :params {:textDocument {:uri provider-uri}}}
                  (request "saved" "textDocument/hover" point)
                  (request "unknown" "typespec/unsupported" nil)
                  (request "shutdown" "shutdown" nil)
                  (request "after" "textDocument/hover" point)
                  {:method "exit"}]
        wire (apply str (lsp-frame "{")
                    (map #(lsp-frame (json/write-str (assoc % :jsonrpc "2.0") :escape-unicode false)) messages))
        input (ByteArrayInputStream. (.getBytes wire StandardCharsets/UTF_8))
        output (ByteArrayOutputStream.)]
    (try
      (io/make-parents provider)
      (spit provider saved)
      (is (= 0 (#'main/lsp! (.getParent root) nil {} false input output)))
      (let [parts (rest (str/split (.toString output StandardCharsets/UTF_8) #"Content-Length: \d+\r\n\r\n"))
            replies (mapv #(json/read-str % :key-fn keyword) parts)
            turns (into {} (map (juxt :id identity)) replies)]
        (is (= [nil "before" "init" "hover" "expression" "definition" "clean" "dirty" "changed"
                "saved" "unknown" "shutdown" "after"]
               (mapv :id replies)))
        (is (= -32700 (get-in turns [nil :error :code])))
        (is (= -32002 (get-in turns ["before" :error :code])))
        (is (= "utf-16" (get-in turns ["init" :result :capabilities :positionEncoding])))
        (is (= 2 (get-in turns ["init" :result :capabilities :textDocumentSync :change])))
        (is (= "lsp.api/title [:-> int?]\n\nExpression type  int?" (get-in turns ["hover" :result :contents :value])))
        (is (= cursor (get-in turns ["hover" :result :range :start :character])))
        (is (= (+ cursor (count "a/title")) (get-in turns ["hover" :result :range :end :character])))
        (is (= "int?" (get-in turns ["expression" :result :contents :value])))
        (is (= (uri (.getCanonicalFile provider)) (get-in turns ["definition" :result 0 :uri])))
        (is (= {:line 2 :character 6} (get-in turns ["definition" :result 0 :range :start])))
        (is (= {:kind "full" :items []} (select-keys (get-in turns ["clean" :result]) [:kind :items])))
        (is (string? (get-in turns ["clean" :result :resultId])))
        (is (= ["TSP2345"] (mapv :code (get-in turns ["dirty" :result :items]))))
        (is (= "lsp.api/title [:-> keyword?]\n\nExpression type  keyword?" (get-in turns ["changed" :result :contents :value])))
        (is (= "lsp.api/title [:-> string?]\n\nExpression type  string?" (get-in turns ["saved" :result :contents :value])))
        (is (= -32601 (get-in turns ["unknown" :error :code])))
        (is (nil? (get-in turns ["shutdown" :result])))
        (is (= -32600 (get-in turns ["after" :error :code])))
        (is (= saved (slurp provider)))
        (is (not (.exists client))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest language-server-links-unknown-origins-and-refreshes-moved-notes
  (let [root (.getCanonicalPath (io/file "."))
        uri #(str (.toUri (.toPath (io/file root %))))
        state {:phase :ready :root root :documents {}}
        origin {:file "src/provider.clj" :pos {:row 2 :col 10 :end-row 2 :end-col 11}
                :reason :untyped-parameter :symbol 'x}
        issue {:code "TSP210-01" :severity :warning :file "src/client.clj"
               :pos {:row 5 :col 8} :message "compatibility not checked" :reasons #{:unknown}
               :related [{:file "src/client.clj" :pos {:row 3 :col 1} :message "contract"}]}
        pull (fn [source previous]
               (let [opts {:diagnostics (fn [& _] [(assoc issue :unknown-origin source)])
                           :diagnostic-data #'main/lsp-diagnostic-data}
                     request {"jsonrpc" "2.0" "method" "textDocument/diagnostic" "id" 1
                              "params" {"textDocument" {"uri" (uri (:file issue))} "previousResultId" previous}}]
                 (:result (second (#'lsp/message-result state opts request)))))
        {:keys [items resultId]} (pull origin nil)
        notes (:relatedInformation (first items))]
    (is (= ["contract" "parameter x has no type"] (mapv :message notes)))
    (is (= {:uri (uri (:file origin)) :range {:start {:line 1 :character 9} :end {:line 1 :character 10}}}
           (:location (second notes))))
    (is (= "unchanged" (:kind (pull origin resultId))))
    (is (= "full" (:kind (pull (assoc-in origin [:pos :col] 9) resultId))))
    (doseq [source [nil (dissoc origin :pos) (assoc origin :file "classpath:provider.clj")]]
      (is (= [(first notes)] (get-in (pull source resultId) [:items 0 :relatedInformation]))))))

(deftest language-server-reuses-only-an-identical-project-check
  (let [root (.toFile (Files/createTempDirectory "typespec-pulls" (make-array FileAttribute 0)))
        config (io/file root "typespec.edn")
        external (io/file root "vendor.edn")
        closed (io/file root "src/closed.clj")
        cache (atom nil)
        session (#'main/session-opts {::main/diagnostic-cache cache ::main/capture-sources true
                                     ::check/diagnostics-only true :baseline nil})
        calls (atom 0)
        classpath (atom ["a"])
        check-files check/check-files
        pull (fn [expr]
               (let [buffer (edits/source-snapshot (.getBytes (str "(ns open (:require [vendor :as v]))\n" expr)
                                                             StandardCharsets/UTF_8))]
                 (:diagnostics (main/run-check root nil (assoc session ::main/source-buffers {"src/open.clj" buffer})))))]
    (try
      (io/make-parents closed)
      (spit closed "(ns closed) (inc 1)")
      (spit config "{:externs [\"vendor.edn\"]}")
      (spit external "{vendor/run [int? :-> int?]}")
      (with-redefs-fn {#'check/check-files (fn [files opts] (swap! calls inc) (check-files files opts))
                       #'incremental/cache-classloader? (constantly true)
                       #'incremental/classpath-inputs (fn [] @classpath)}
        (fn []
          (is (empty? (pull "(v/run 1)")))
          (is (empty? (pull "(v/run 1)")))
          (is (= 1 @calls))
          (is (= #{:diagnostics} (set (keys (:report @cache)))))
          (let [bad "(v/run \"x\")"
                issues (pull bad)]
            (is (= ["TSP2345"] (mapv :code issues)))
            (is (= issues (pull bad)))
            (is (= 2 @calls))
            (spit external "{vendor/run [string? :-> int?]}")
            (is (empty? (pull bad)))
            (spit closed "(ns closed) (inc :x)")
            (is (= ["src/closed.clj"] (mapv :file (pull bad))))
            (io/delete-file closed)
            (is (empty? (pull bad)))
            (is (= 5 @calls))
            (reset! classpath ["b"])
            (pull bad)
            (is (= 6 @calls))
            (spit config "{:externs [\"vendor.edn\"] :strict-nil true}")
            (pull bad)
            (is (= 7 @calls))
            (dotimes [_ 2] (is (seq (pull "("))))
            (is (= 9 @calls))
            (is (not (.exists (io/file root ".typespec/check-cache.edn")))))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest language-server-reuses-unchanged-document-diagnostic-reports
  (let [root (.getCanonicalPath (io/file "."))
        uri (str (.toUri (.toPath (io/file root "src/client.clj"))))
        state {:phase :ready :root root :documents {} :quickfix? true}
        issue {:code "TSP7023" :severity "warning" :id "fix-id" :file "src/client.clj" :file_sha "before"
               :message "reflective call" :range {:start [2 1] :end [2 17]}
               :fixes [{:title "Add hint" :risk "safe" :edits []}]}
        project (atom [issue])
        prepared (atom [])
        opts {:diagnostics (fn [& _] @project)
              :diagnostic-data (fn [entry] (swap! prepared conj (:file entry)) entry)}
        pull (fn [previous-id]
               (let [request {"jsonrpc" "2.0" "method" "textDocument/diagnostic" "id" 1
                              "params" {"textDocument" {"uri" uri} "previousResultId" previous-id}}]
                 (:result (second (#'lsp/message-result state opts request)))))]
    (let [{:keys [kind resultId items]} (pull nil)]
      (is (= "full" kind))
      (is (= ["TSP7023"] (mapv :code items)))
      (is (string? resultId))
      (is (= {:kind "unchanged" :resultId resultId} (pull resultId)))
      (swap! project conj (assoc issue :file "src/unrelated.clj"))
      (is (= {:kind "unchanged" :resultId resultId} (pull resultId)))
      (is (= (repeat 3 "src/client.clj") @prepared))
      (swap! project assoc 0 (assoc issue :file_sha "after"))
      (let [changed (pull resultId)]
        (is (= "full" (:kind changed)))
        (is (not= resultId (:resultId changed)))
        (is (= "after" (get-in changed [:items 0 :data :sha256])))
        (reset! project [])
        (let [cleared (pull (:resultId changed))]
          (is (= {:kind "full" :items []} (dissoc cleared :resultId)))
          (is (= {:kind "unchanged" :resultId (:resultId cleared)} (pull (:resultId cleared)))))))))

(deftest language-server-updates-other-open-documents-on-a-pull
  (let [root (.getCanonicalPath (io/file "."))
        uri #(str (.toUri (.toPath (io/file root %))))
        provider (uri "src/provider.clj")
        client (uri "src/client.clj")
        issue {:code "TSP2345" :severity "error" :file "src/client.clj"
               :message "not assignable" :range {:start [2 1] :end [2 17]}}
        project (atom [issue])
        runs (atom 0)
        step (fn [state msg]
               (#'lsp/message-result state {:default-root root
                                            :diagnostics (fn [& _] (swap! runs inc) @project)}
                                     (assoc msg "jsonrpc" "2.0")))
        open #(hash-map "method" "textDocument/didOpen"
                        "params" {"textDocument" {"uri" % "version" 1 "text" ""}})
        opened (fn [related?]
                 (reduce (fn [state msg] (first (step state msg)))
                         {:phase :new :documents {}}
                         [{"method" "initialize" "id" 1
                           "params" {"capabilities" {"textDocument" {"diagnostic" {"relatedDocumentSupport" related?}}}}}
                          (open provider) (open client)]))
        pull (fn [state previous-id]
               (let [[state reply] (step state {"method" "textDocument/diagnostic" "id" 2
                                               "params" {"textDocument" {"uri" provider}
                                                         "previousResultId" previous-id}})]
                 [state (:result reply)]))]
    (let [[state initial] (pull (opened true) nil)
          id (:resultId initial)]
      (is (= 1 @runs))
      (is (empty? (:items initial)))
      (is (= ["TSP2345"] (mapv :code (get-in initial [:relatedDocuments client :items]))))
      (is (= {:kind "unchanged" :resultId id} (second (pull state id))))
      (is (nil? (:relatedDocuments (second (pull (opened false) nil)))))
      (reset! project [])
      (let [[cleared report] (pull state id)
            canceled (first (step cleared {"method" "$/cancelRequest" "params" {"id" 2}}))
            closed (first (step cleared {"method" "textDocument/didClose"
                                         "params" {"textDocument" {"uri" client}}}))]
        (is (= "full" (:kind report)))
        (is (= [] (get-in report [:relatedDocuments client :items])))
        (is (= {:kind "unchanged" :resultId id} (second (pull cleared id))))
        (is (= report (second (pull canceled id))))
        (reset! project [issue])
        (is (= {:kind "unchanged" :resultId id} (second (pull closed id))))))))

(deftest language-server-finds-references-in-open-and-saved-sources
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-lsp-refs" (make-array FileAttribute 0))))
        provider (io/file root "src/api.clj")
        client (io/file root "src/client.clj")
        uri #(str (.toUri (.toPath %)))
        provider-source "(ns refs.api)\n(defn label [x] x)\n(defn- secret [] 1)\n(secret)\n"
        client-header "(ns refs.client (:require [refs.api :as api :refer [label] :rename {label renamed}]))"
        use-line "[\"😀\" (api/label 1) (renamed 2) #'api/label]"
        shadow-line "(defn unrelated [renamed] [(renamed) (let [renamed inc] (renamed 1)) (renamed)])"
        current-source (str client-header "\n" use-line "\n" shadow-line "\n")
        request (fn [id file line character declaration?]
                  {:id id :method "textDocument/references"
                   :params {:textDocument {:uri (uri file)} :position {:line line :character character}
                            :context {:includeDeclaration declaration?}}})
        highlight (fn [id file line character]
                    (assoc (request id file line character false) :method "textDocument/documentHighlight"))
        save {:method "textDocument/didOpen"
              :params {:textDocument {:uri (uri client) :version 1 :text current-source}}}
        messages [{:id "init" :method "initialize"}
                  (request "saved" provider 1 6 false)
                  save
                  (request "declaration" provider 1 6 true)
                  (request "use" client 1 (.indexOf ^String use-line "api/label") false)
                  (request "private" provider 3 1 true)
                  (request "local" client 2 (.indexOf ^String shadow-line "renamed") false)
                  (request "shadow" client 2 (.indexOf ^String shadow-line "renamed 1") true)
                  (highlight "here" client 1 (.indexOf ^String use-line "renamed"))
                  (highlight "inner" client 2 (.indexOf ^String shadow-line "renamed inc"))
                  (highlight "blank" client 1 0)
                  (highlight "self" provider 2 7)
                  {:id "shutdown" :method "shutdown"}
                  {:method "exit"}]
        wire (apply str (map #(lsp-frame (json/write-str (assoc % :jsonrpc "2.0") :escape-unicode false)) messages))
        input (ByteArrayInputStream. (.getBytes wire StandardCharsets/UTF_8))
        output (ByteArrayOutputStream.)]
    (try
      (io/make-parents provider)
      (spit provider provider-source)
      (spit (io/file root "typespec.edn") "{:incremental true}")
      (spit client (str client-header "\n(api/label 0)\n" shadow-line "\n"))
      (main/run-check root nil {::check/diagnostics-only true})
      (is (= 0 (#'main/lsp! (str root) nil {} true input output)))
      (let [replies (into {} (map (juxt :id #(get % :result)))
                          (map #(json/read-str % :key-fn keyword)
                               (rest (str/split (.toString output StandardCharsets/UTF_8) #"Content-Length: \d+\r\n\r\n"))))
            site (fn [file line col width]
                   {:uri (uri file) :range {:start {:line line :character col} :end {:line line :character (+ col width)}}})
            references [(site client 1 (.indexOf ^String use-line "api/label") 9)
                        (site client 1 (.indexOf ^String use-line "renamed") 7)
                        (site client 1 (.lastIndexOf ^String use-line "api/label") 9)]]
        (is (true? (get-in replies ["init" :capabilities :referencesProvider])))
        (is (true? (get-in replies ["init" :capabilities :documentHighlightProvider])))
        (is (= (mapv #(dissoc % :uri) references) (get replies "here")))
        (is (= (mapv #(dissoc % :uri) (get replies "shadow")) (get replies "inner")))
        (is (nil? (get replies "blank")))
        (is (= (mapv #(dissoc % :uri) (get replies "private")) (get replies "self")))
        (is (= [(site client 1 1 9)] (get replies "saved")))
        (is (= (into [(site provider 1 6 5)] references) (get replies "declaration")))
        (is (= references (get replies "use")))
        (is (= [(site provider 2 7 6) (site provider 3 1 6)] (get replies "private")))
        (is (= [(site client 2 (.indexOf ^String shadow-line "renamed)") 7)
                (site client 2 (.lastIndexOf ^String shadow-line "renamed)") 7)]
               (get replies "local")))
        (is (= [(site client 2 (.indexOf ^String shadow-line "renamed inc") 7)
                (site client 2 (.indexOf ^String shadow-line "renamed 1") 7)]
               (get replies "shadow"))))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest editor-finds-spec-keyword-references-in-source-and-metadata
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-spec-references" (make-array FileAttribute 0))))
        provider (io/file root "src/provider.clj")
        extension (io/file root "src/second.clj")
        client (io/file root "src/client.cljc")
        metadata-line "(defn ^{:t/sig '[::p/code :-> ::p/code]} echo [x] x)"
        map-line "#:spec.provider{:code \"text\"}"
        contents (str/join "\n" ["(ns spec.client (:require [spec.provider :as p]))"
                                   metadata-line map-line
                                   "#?(:clj :other/key :cljs :spec.provider/code)"
                                   "#_:spec.provider/code"])
        session (assoc (#'main/session-opts {::check/capture-definitions true})
                       ::main/source-buffers {(str client) (edits/source-snapshot (.getBytes contents StandardCharsets/UTF_8))})
        column (inc (.indexOf ^String metadata-line "::p/code"))
        site (fn [file row col width] {:file file :range {:start [row col] :end [row (+ col width)]}})]
    (try
      (io/make-parents provider)
      (spit provider "(ns spec.provider (:require [clojure.spec.alpha :as s]))\n(s/def ::code string?)")
      (spit extension "(ns spec.other (:require [clojure.spec.alpha :as s]))\n(s/def :spec.provider/code string?)")
      (let [sites [(site "src/client.cljc" 2 column 8)
                   (site "src/client.cljc" 2 (inc (.lastIndexOf ^String metadata-line "::p/code")) 8)
                   (site "src/client.cljc" 3 (inc (.indexOf ^String map-line ":code")) 5)]
            [definition] (:definitions (#'main/type-at-report root [] session (str client) 2 column))]
        (is (= (mapv :range sites) (#'main/editor-highlights root [] session (str client) 2 column)))
        (is (= sites (#'main/editor-references root [] session (str client) 2 column false)))
        (is (= (into sites [(site "src/provider.clj" 2 8 6) (site "src/second.clj" 2 8 19)])
               (#'main/editor-references root [] session (str provider) 2 9 true)))
        (is (= [:spec ":spec.provider/code"] ((juxt :kind :name) definition)))
        (is (not (.exists client))))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest editor-highlights-revalidate-open-buffers-between-cursor-moves
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-highlights" (make-array FileAttribute 0))))
        file (str (io/file root "src/example.clj"))
        session (assoc (#'main/session-opts {}) ::main/document-cache (atom nil))
        calls (atom 0)
        run check/check-files
        query (fn [source col]
                (let [snapshot (edits/source-snapshot (.getBytes ^String source StandardCharsets/UTF_8))]
                  (#'main/editor-highlights root [] (assoc session ::main/source-buffers {file snapshot}) file 2 col)))
        source "(ns example)\n(let [x 1] [x x])"
        edited "(ns example)\n(let [x 1] [x 0])"]
    (try
      (io/make-parents file)
      (with-redefs [check/check-files (fn [& args] (swap! calls inc) (apply run args))]
        (is (= [7 13 15] (mapv (comp second :start) (query source 7))))
        (is (= [7 13 15] (mapv (comp second :start) (query source 15))))
        (let [snapshot (edits/source-snapshot (.getBytes ^String source StandardCharsets/UTF_8))
              buffers {file snapshot}]
          (is (= "1" (:type (#'main/editor-hover session root [] buffers file 2 13))))
          (is (= [{:at [2 8] :type "int?"}]
                 (::main/inlay-hints (#'main/editor-document root [] (assoc session ::main/source-buffers buffers) file)))))
        (is (= 1 @calls))
        (is (empty? (query edited 15)))
        (is (= [7 13] (mapv (comp second :start) (query edited 13))))
        (is (= 2 @calls)))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest editor-references-check-only-the-connected-sources
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-ref-component" (make-array FileAttribute 0))))
        provider (io/file root "src/provider.clj")
        client (io/file root "src/client.clj")
        other (io/file root "src/other.clj")
        visit @#'check/check-source-file!
        visited (atom [])
        session (#'main/session-opts {})
        query (fn []
                (reset! visited [])
                (with-redefs-fn {#'check/check-source-file! (fn [file & args]
                                                             (swap! visited conj (.getName (io/file (:file file))))
                                                             (apply visit file args))}
                  #(let [sites (#'main/editor-references root [] session (str provider) 2 7 true)]
                     [sites @visited])))]
    (try
      (io/make-parents provider)
      (spit provider "(ns provider)\n(defn label [] 0)")
      (spit client "(ns client)\n(require '[provider :as p])\n(p/label)")
      (spit other "(ns other)\n(inc 9)")
      (let [[sites body-files] (query)]
        (is (= ["src/client.clj" "src/provider.clj"] (mapv :file sites)))
        (is (= ["client.clj" "provider.clj"] body-files))
        (is (= [sites ["client.clj" "other.clj" "provider.clj"]]
               (with-redefs [incremental/focused-component (constantly nil)] (query))))
        (spit other "(ns other)\n(defmacro runtime-form [x] x)")
        (is (= [sites ["client.clj" "other.clj" "provider.clj"]] (query))))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest language-server-pulls-workspace-diagnostics-and-clears-old-results
  (let [root (.getCanonicalPath (io/file "."))
        open-file (.getCanonicalPath (io/file root "src/open.clj"))
        open-uri (str (.toUri (.toPath (io/file open-file))))
        closed-uri (str (.toUri (.toPath (io/file root "src/closed.cljc"))))
        diagnostic (fn [file] {:code "TSP2345" :severity "error" :file file :message "not assignable"
                               :range {:start [2 1] :end [2 8]}})
        project (atom [(diagnostic "src/closed.cljc") (diagnostic "src/open.clj")])
        runs (atom 0)
        opts {:diagnostics (fn [& _] (swap! runs inc) @project) :default-root root}
        initial {:phase :new :documents {}}
        [ready init] (#'lsp/message-result initial opts {"jsonrpc" "2.0" "method" "initialize" "id" 1})
        opened (assoc-in ready [:documents open-file] {:uri open-uri :version 19 :snapshot (delay {:text ""})})
        workspace (fn [previous] {"jsonrpc" "2.0" "method" "workspace/diagnostic" "id" 2
                                  "params" {"previousResultIds" previous}})
        response (fn [state request] (second (#'lsp/message-result state opts request)))
        reports #(get-in % [:result :items])
        initial-reports (reports (response opened (workspace [])))
        previous (mapv (fn [{:keys [uri resultId]}] {"uri" uri "value" resultId}) initial-reports)]
    (is (true? (get-in init [:result :capabilities :diagnosticProvider :workspaceDiagnostics])))
    (is (= [[closed-uri nil "full"] [open-uri 19 "full"]]
           (mapv (juxt :uri :version :kind) initial-reports)))
    (is (every? #(= ["TSP2345"] (mapv :code (:items %))) initial-reports))
    (let [versioned (assoc-in opened [:documents open-file :version] 20)
          clean (reports (response versioned (workspace previous)))]
      (is (= [[closed-uri nil "unchanged"] [open-uri 20 "unchanged"]] (mapv (juxt :uri :version :kind) clean)))
      (reset! project [(diagnostic "src/open.clj")])
      (let [cleared (reports (response versioned (workspace previous)))]
        (is (= {:uri closed-uri :version nil :kind "full" :resultId "empty" :items []} (first cleared)))
        (is (= (peek clean) (peek cleared)))))
    (is (= -32602 (get-in (response opened (workspace {})) [:error :code])))
    (let [outputs (ByteArrayOutputStream.)
          document {"jsonrpc" "2.0" "method" "textDocument/diagnostic" "id" 3
                    "params" {"textDocument" {"uri" open-uri}}}
          before @runs]
      (#'lsp/respond-batch! opened opts [{:message (workspace [])} {:message document}]
                           outputs (ConcurrentHashMap.))
      (is (= (inc before) @runs)))))

(deftest language-server-batches-pulls-until-the-next-buffer-change
  (let [root (.getCanonicalPath (io/file "."))
        path (.getCanonicalPath (io/file root "src/batched.clj"))
        uri (str (.toUri (.toPath (io/file path))))
        request (fn [id] {:message {"jsonrpc" "2.0" "id" id "method" "textDocument/diagnostic"
                                    "params" {"textDocument" {"uri" uri}}}})
        update-document (fn [version text]
                          {:message {"jsonrpc" "2.0" "method" "textDocument/didChange"
                                     "params" {"textDocument" {"uri" uri "version" version}
                                               "contentChanges" [{"text" text}]}}})
        pending (LinkedBlockingQueue.)
        outstanding (ConcurrentHashMap.)
        output (ByteArrayOutputStream.)
        snapshots (atom [])
        formatted (atom [])
        diagnostic @#'lsp/diagnostic
        respond (fn [state opts batch output outstanding]
                  (with-redefs-fn {#'lsp/diagnostic (fn [root quickfix? entry]
                                                    (swap! formatted conj (:message entry))
                                                    (diagnostic root quickfix? entry))}
                    #(#'lsp/respond-batch! state opts batch output outstanding)))
        opts {:diagnostics (fn [_ buffers]
                             (let [text (get-in buffers [path :text])]
                               (swap! snapshots conj text)
                               (if (= "before" text)
                                 [{:code "TSP2345" :severity "error" :message "before"
                                   :file path :range {:start [1 1] :end [1 2]}}]
                                 [])))}
        state {:phase :ready :root root
               :documents {path {:uri uri :version 1 :text "before"
                                  :snapshot (delay {:text "before"})}}}]
    (doseq [entry [(request 2) (update-document 2 "after") (request 3) (request 4)]] (.add pending entry))
    (let [batch (#'lsp/diagnostic-batch state (request 1) pending)
          [state] (respond state opts batch output outstanding)
          [changed] (respond state opts [(.poll pending)] output outstanding)
          remaining (#'lsp/diagnostic-batch changed (.poll pending) pending)]
      (is (= [(request 1) (request 2)] batch))
      (is (= [(request 3) (request 4)] remaining))
      (respond changed opts remaining output outstanding)
      (is (= ["before" "after"] @snapshots))
      (is (= ["before"] @formatted))
      (let [replies (mapv #(json/read-str % :key-fn keyword)
                          (rest (str/split (.toString output StandardCharsets/UTF_8) #"Content-Length: \d+\r\n\r\n")))]
        (is (= [1 2 3 4] (mapv :id replies)))
        (is (= [1 1 0 0] (mapv #(count (get-in % [:result :items])) replies)))))))

(deftest language-server-cancels-queued-and-running-requests
  (let [outstanding (ConcurrentHashMap.)
        path (.getCanonicalPath (io/file "src/canceled.clj"))
        uri (str (.toUri (.toPath (io/file path))))
        state {:phase :ready :root "." :documents {}}
        hover {:message {"jsonrpc" "2.0" "method" "textDocument/hover" "id" 10
                         "params" {"textDocument" {"uri" uri} "position" {"line" 0 "character" 0}}}}
        cancel {:message {"jsonrpc" "2.0" "method" "$/cancelRequest" "params" {"id" 10}}}
        register #(#'lsp/track-request outstanding %)
        queued (register hover)
        calls (atom 0)
        run (fn [request inspect]
              (second (#'lsp/process-item state {:inspect inspect} outstanding request)))]
    (register cancel)
    (is (= -32800 (get-in (run queued (fn [& _] (swap! calls inc))) [:error :code])))
    (is (zero? @calls))
    (is (.isEmpty outstanding))
    (let [running (register hover)
          result (run running (fn [& _] (swap! calls inc) (register cancel) {:type "string?"}))]
      (is (= -32800 (get-in result [:error :code])))
      (is (= 1 @calls))
      (is (.isEmpty outstanding)))
    (register cancel)
    (is (= "string?" (get-in (run (register hover) (constantly {:type "string?"})) [:result :contents :value])))
    (is (.isEmpty outstanding))))

(deftest language-server-cancels-completion-and-serves-the-next-prefix
  (let [file (.getCanonicalFile (io/file "src/canceled.clj"))
        uri (str (.toUri (.toPath file)))
        state {:phase :ready :root "." :documents {(.getPath file) {:snapshot (delay {:text "(: user)"})}}}
        outstanding (ConcurrentHashMap.)
        register #(#'lsp/track-request outstanding {:message %})
        cancel #(register {"jsonrpc" "2.0" "method" "$/cancelRequest" "params" {"id" "keys"}})
        calls (atom [])
        query (fn [when-cancel]
                (let [request (register {"jsonrpc" "2.0" "id" "keys" "method" "textDocument/completion"
                                         "params" {"textDocument" {"uri" uri}
                                                   "position" {"line" 0 "character" 2}}})
                      output (ByteArrayOutputStream.)
                      complete (fn [& _]
                                 (swap! calls conj :start)
                                 (when (= :running when-cancel) (cancel))
                                 (cancellation/checkpoint!)
                                 (swap! calls conj :finish)
                                 [{:label ":name"}])]
                  (when (= :queued when-cancel) (cancel))
                  (#'lsp/respond-batch! state {:completion complete} [request] output outstanding)
                  (is (.isEmpty outstanding))
                  (json/read-str (last (str/split (.toString output StandardCharsets/UTF_8) #"\r\n\r\n"))
                                 :key-fn keyword)))]
    (is (= -32800 (get-in (query :queued) [:error :code])))
    (is (empty? @calls))
    (is (= -32800 (get-in (query :running) [:error :code])))
    (is (= [:start] @calls))
    (is (= [{:label ":name"}] (:result (query nil))))
    (is (= [:start :start :finish] @calls))))

(deftest language-server-shares-a-check-until-all-pulls-cancel
  (doseq [cancel-all? [false true]]
    (let [outstanding (ConcurrentHashMap.)
          output (ByteArrayOutputStream.)
          uri (str (.toUri (.toPath (io/file "src/canceled.clj"))))
          state {:phase :ready :root "." :documents {}}
          register (fn [message] (#'lsp/track-request outstanding {:message message}))
          request (fn [id] (register {"jsonrpc" "2.0" "id" id "method" "textDocument/diagnostic"
                                     "params" {"textDocument" {"uri" uri}}}))
          cancel (fn [id] (register {"jsonrpc" "2.0" "method" "$/cancelRequest" "params" {"id" id}}))
          completed (atom 0)
          opts {:diagnostics (fn [& _]
                               (cancel 10)
                               (when cancel-all? (cancel 11))
                               (cancellation/checkpoint!)
                               (swap! completed inc)
                               [])}]
      (#'lsp/respond-batch! state opts [(request 10) (request 11)] output outstanding)
      (let [replies (mapv #(json/read-str % :key-fn keyword)
                          (rest (str/split (.toString output StandardCharsets/UTF_8) #"Content-Length: \d+\r\n\r\n")))]
        (is (= [10 11] (mapv :id replies)))
        (is (= [-32800 (when cancel-all? -32800)] (mapv #(get-in % [:error :code]) replies)))
        (is (= (if cancel-all? 0 1) @completed))
        (when-not cancel-all? (is (= "full" (get-in (peek replies) [:result :kind]))))
        (is (.isEmpty outstanding))))))

(deftest editor-check-abandons-body-and-leaves-no-partial-cache
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-cancel-body" (make-array FileAttribute 0))))
        file (io/file root "src/canceled.clj")
        cache-file (io/file root ".typespec/check-cache.edn")
        opts {:incremental true ::check/diagnostics-only true}
        canceled? (atom false)
        seen (atom [])
        infer check/infer]
    (try
      (io/make-parents file)
      (spit file "(ns canceled)\n:canceled/stop\n:canceled/after\n")
      (with-redefs [check/infer (fn [ctx node & [arity]]
                                 (when (#{:canceled/stop :canceled/after} (:val node))
                                   (swap! seen conj (:val node))
                                   (reset! canceled? true))
                                 (infer ctx node arity))]
        (binding [cancellation/*requested?* #(deref canceled?)]
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"request canceled"
                                (main/run-check root nil opts)))))
      (is (= [:canceled/stop] @seen))
      (is (not (.exists cache-file)))
      (let [completed (main/run-check root nil opts)
            warm (main/run-check root nil opts)]
        (is (empty? (:diagnostics completed)))
        (is (= {:checked 0 :reused 1} (:incremental warm))))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest language-server-cancels-between-forms-in-a-parallel-body-check
  (let [root (.toFile (Files/createTempDirectory "typespec-parallel-pull" (make-array FileAttribute 0)))
        cache (atom nil)
        opts (#'main/session-opts {::main/diagnostic-cache cache ::check/diagnostics-only true})
        caller (Thread/currentThread)
        seen (atom [])
        infer check/infer]
    (try
      (doseq [n (range 32)]
        (let [file (io/file root (str "src/f" n ".clj"))]
          (io/make-parents file)
          (spit file (str "(ns f" n ")\n"
                          (if (zero? n) ":cancel/here\n:cancel/after\n(inc :bad)" "(inc 1)")))))
      (with-redefs [check/infer (fn [ctx node & [arity]]
                                 (when (#{:cancel/here :cancel/after} (:val node))
                                   (swap! seen conj [(:val node) (identical? caller (Thread/currentThread))]))
                                 (infer ctx node arity))]
        (binding [cancellation/*requested?* #(seq @seen)]
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"request canceled"
                                (main/run-check root nil opts)))))
      (is (= [[:cancel/here false]] @seen))
      (is (nil? @cache))
      (let [pull (:diagnostics (main/run-check root nil opts))]
        (is (= ["TSP2345"] (mapv :code pull)))
        (is (= (:diagnostics (main/run-check root nil {::check/diagnostics-only true})) pull)))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest language-server-resolves-a-versioned-quickfix
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-lsp-fix" (make-array FileAttribute 0))))
        file (io/file root "src/editor.clj")
        uri (str (.toUri (.toPath file)))
        saved "(ns editor)\n1"
        body "(ns editor)\r\n(defn label [f] (when (instance? java.io.File f) (do \"Имя 😀\" (.getName f))))\r\n"
        snapshot (edits/source-snapshot (.getBytes body StandardCharsets/UTF_8))
        client {:workspace {:workspaceEdit {:documentChanges true}}
                :textDocument {:diagnostic {:dataSupport true}
                               :codeAction {:codeActionLiteralSupport {:codeActionKind {:valueSet ["quickfix"]}}
                                            :dataSupport true :resolveSupport {:properties ["edit"]}}}}
        document {:uri uri}]
    (try
      (io/make-parents file)
      (spit file saved)
      (spit (io/file root "typespec.edn") "{:incremental true}")
      (let [check (main/run-check root nil {::main/source-buffers {(str file) snapshot}})
            diagnostic (first (filter edits/safe-fix (:diagnostics check)))
            fix (edits/safe-fix diagnostic)
            sha (:sha256 snapshot)
            tagged {:source "typespec"
                    :data {:id (:id diagnostic) :sha256 sha :title (:title fix)}}
            candidate {:title (:title fix) :kind "quickfix" :diagnostics [tagged]
                       :data {:uri uri :version 3 :id (:id diagnostic) :sha256 sha}}
            request (fn [id method params] {:id id :method method :params params})
            region {:start {:line 1 :character 0} :end {:line 2 :character 0}}
            messages [(request "init" "initialize" {:capabilities client})
                      {:method "textDocument/didOpen"
                       :params {:textDocument (assoc document :version 3 :text body)}}
                      (request "issues" "textDocument/diagnostic" {:textDocument document})
                      (request "actions" "textDocument/codeAction"
                               {:textDocument document :range region :context {:diagnostics [tagged]}})
                      (request "filter" "textDocument/codeAction"
                               {:textDocument document :range region
                                :context {:diagnostics [tagged] :only ["refactor"]}})
                      (request "fix" "codeAction/resolve" candidate)
                      {:method "textDocument/didChange"
                       :params {:textDocument (assoc document :version 4)
                                :contentChanges [{:text (str body "\r\n")}]}}
                      (request "stale" "codeAction/resolve" candidate)
                      (request "shutdown" "shutdown" nil)
                      {:method "exit"}]
            wire (apply str (map #(lsp-frame (json/write-str (assoc % :jsonrpc "2.0") :escape-unicode false)) messages))
            input (ByteArrayInputStream. (.getBytes wire StandardCharsets/UTF_8))
            output (ByteArrayOutputStream.)]
        (is (some? fix))
        (is (= 0 (#'main/lsp! (str root) nil {} true input output)))
        (let [parts (rest (str/split (.toString output StandardCharsets/UTF_8) #"Content-Length: \d+\r\n\r\n"))
              replies (into {} (map (fn [part] (let [reply (json/read-str part :key-fn keyword)] [(:id reply) reply]))) parts)
              action (get-in replies ["fix" :result :edit :documentChanges 0])
              edit (first (:edits action))
              point (fn [{:keys [line character]}] [(inc line) (inc character)])]
          (is (= {:codeActionKinds ["quickfix"] :resolveProvider true}
                 (get-in replies ["init" :result :capabilities :codeActionProvider])))
          (is (= (:data tagged) (get-in replies ["issues" :result :items 0 :data])))
          (is (= [candidate] (get-in replies ["actions" :result])))
          (is (= [] (get-in replies ["filter" :result])))
          (is (= (assoc document :version 3) (:textDocument action)))
          (is (= (first (:edits fix))
                 {:range (update-vals (:range edit) point) :text (:newText edit)}))
          (is (= -32801 (get-in replies ["stale" :error :code])))
          (is (= saved (slurp file)))
          (is (not (.exists (io/file root ".typespec/check-cache.edn"))))))
      (finally (doseq [entry (reverse (file-seq root))] (io/delete-file entry true))))))

(deftest oversized-cache-preserves-the-last-usable-snapshot
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-cache-cap" (make-array FileAttribute 0))))
        source (io/file root "src/data.clj")
        cache (io/file root ".typespec/check-cache.edn")
        small "(ns data)\n(defn greet [] \"hello\")\n"
        large (str "(ns data)\n" (str/join "\n" (repeat 120 "(subs :invalid 0)")))
        options {:incremental true ::check/diagnostics-only true}]
    (try
      (io/make-parents source)
      (spit source small)
      (with-redefs-fn {#'incremental/cache-size-limit 8192}
        (fn []
          (is (= {:checked 1 :reused 0} (:incremental (main/run-check root nil options))))
          (let [snapshot (slurp cache)]
            (spit source large)
            (let [changed (main/run-check root nil options)
                  fresh (main/run-check root nil (assoc options :incremental false))]
              (is (= 120 (count (filter #(= :error (:severity %)) (:diagnostics changed)))))
              (is (= (:diagnostics fresh) (:diagnostics changed)))
              (is (= snapshot (slurp cache))))
            (spit source small)
            (is (= {:checked 0 :reused 1} (:incremental (main/run-check root nil options)))))))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest cli-validates-the-configured-source-path-shape
  (let [root (.toFile (Files/createTempDirectory "typespec-source-config" (make-array FileAttribute 0)))
        source (io/file root "src/example.clj")
        config (io/file root "typespec.edn")
        run-cli (fn [args]
                  (let [status (volatile! nil)
                        output (with-out-str (vreset! status (#'main/check-cli root args {:json true} {} nil)))]
                    [@status (json/read-str output)]))]
    (try
      (io/make-parents source)
      (spit source "(ns example)\n(subs :invalid 0)")
      (spit config "{:paths [\"src\"]}")
      (let [[status :as vector-result] (run-cli [])]
        (is (= 1 status))
        (spit config "{:paths #{\"src\"}}")
        (is (= vector-result (run-cli [])))
        (doseq [invalid ["\"src\"" ":src" "[\"src\" 7]" "{:sources \"src\"}"]]
          (spit config (str "{:paths " invalid "}"))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"configured :paths must be a collection of path strings"
                                (run-cli [])))
          (is (= vector-result (run-cli ["src"])))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest diagnostic-pulls-reuse-only-identical-declaration-inputs
  (let [root (.toFile (Files/createTempDirectory "typespec-pull-index" (make-array FileAttribute 0)))
        provider (io/file root "src/provider.clj")
        client (io/file root "src/client.clj")
        session (#'main/session-opts {::main/diagnostic-cache (atom nil) ::main/capture-sources true
                                     ::check/diagnostics-only true :baseline nil})
        index (::main/load-time-index-cache session)
        pull (fn [text]
               (let [buffers (when text {"src/provider.clj" (edits/source-snapshot
                                                             (.getBytes ^String text StandardCharsets/UTF_8))})]
                 (mapv :code (:diagnostics (main/run-check root nil (assoc session ::main/source-buffers buffers))))))]
    (try
      (io/make-parents provider)
      (spit provider "(ns provider) (do (defn value [] 1))")
      (spit client "(ns client (:require [provider :as p])) (inc (p/value))")
      (with-redefs-fn {#'incremental/cache-classloader? (constantly true)
                       #'incremental/classpath-inputs (constantly [])}
        (fn []
          (is (empty? (pull nil)))
          (let [before @index]
            (is (some? (get before (str client))))
            (is (= ["TSP2345"] (pull "(ns provider) (do (defn value [] \"wrong\"))")))
            (is (identical? (get before (str client)) (get @index (str client))))
            (is (not (identical? (get before (str provider)) (get @index (str provider)))))
            (is (empty? (pull nil)))
            (io/delete-file provider)
            (pull nil)
            (is (not (contains? @index (str provider))))
            (is (identical? (get before (str client)) (get @index (str client)))))))
      (finally (doseq [file (reverse (file-seq root))] (.delete file))))))

(deftest editor-declaration-index-follows-wrapped-functions-in-buffers
  (let [root (.toFile (Files/createTempDirectory "typespec-declaration-index" (make-array FileAttribute 0)))
        provider (io/file root "src/provider.clj")
        client (io/file root "src/client.clj")
        saved "(ns provider)\n(do (defn value [] \"ready\"))"
        changed "(ns provider)\n(do (defn value [] 7))"
        request {"command" "type-at" "file" "src/client.clj" "line" 2 "column" 1}
        session (#'main/session-opts {})
        index (::main/load-time-index-cache session)]
    (try
      (io/make-parents provider)
      (spit provider saved)
      (spit client "(ns client (:require [provider :as p]))\n(p/value)")
      (let [initial (#'main/serve-request root [] session request)
            client-index (get @index (str client))
            provider-index (get @index (str provider))
            edited (#'main/serve-request root [] session (assoc request "buffers" {"src/provider.clj" changed}))]
        (is (= "string?" (:type initial)) initial)
        (is (= "int?" (:type edited)) edited)
        (is (some? client-index))
        (is (identical? client-index (get @index (str client))))
        (is (not (identical? provider-index (get @index (str provider)))))
        (is (= "string?" (:type (#'main/serve-request root [] session request))))
        (io/delete-file provider)
        (#'main/serve-request root [] session request)
        (is (not (contains? @index (str provider))))
        (is (identical? client-index (get @index (str client))))
        (spit provider changed)
        (is (= "int?" (:type (#'main/serve-request root [] session request)))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest incremental-cache-chunks-use-encoded-byte-limits
  (let [data {:message (str (apply str (repeat 8180 "x")) "😀" (apply str (repeat 8000 "λ")))
              :range [1 2 3 4] :tags #{:a :b}}
        expected (str (pr-str data) "\n")
        size (alength (.getBytes expected StandardCharsets/UTF_8))
        {:keys [chunks] :as section} (binding [*print-length* 1 *print-level* 1 *print-readably* false]
                                       (#'incremental/cache-section data (inc size)))
        out (ByteArrayOutputStream.)]
    (is (= size (:size section)))
    (is (< 1 (count chunks)))
    (doseq [^bytes chunk chunks] (.write out chunk))
    (is (= expected (.toString out "UTF-8")))
    (is (nil? (#'incremental/cache-section data size)))
    (is (nil? (#'incremental/cache-section data 512)))))

(deftest incremental-cache-can-keep-the-body-when-the-report-is-too-large
  (let [manifest {:version @#'incremental/cache-version :source-key "sources" :fingerprint "policy"}
        report {:files [] :result {:message (apply str (repeat 9000 "λ"))}}
        body {:entries {:file 1} :guard-results {}}]
    (with-redefs-fn {#'incremental/cache-size-limit 512}
      (fn []
        (let [payload (#'incremental/cache-payload manifest (:entries body) {} report)
              out (ByteArrayOutputStream.)]
          (doseq [^bytes chunk payload] (.write out chunk))
          (is (= [(assoc manifest :body-size (inc (count (pr-str body)))) body]
                 (mapv clojure.edn/read-string (str/split-lines (.toString out "UTF-8"))))))))))

(deftest origin-filter-and-renderer-cover-computed-key-selections
  (let [source "(ns selection (:require [clojure.spec.alpha :as s]))
(defn numbers {:t/sig '[(s/map-of keyword? int?) :-> int?]} [x] (count x))
(defn open-selector {:t/sig '[(s/coll-of keyword? :kind vector?) :-> int?]} [ks]
  (numbers (select-keys {:n 1} ks)))
(defn closed-selector [] (numbers (select-keys {:n 1} [:n])))"
        ds (:diagnostics (check/check-files [(parse/parse-string "selection.clj" source)] {}))
        [opts] (#'main/parse-args ["--origin" "unresolved-map-selection"])]
    (is (= 1 (count ds)))
    (is (= ds (#'main/select-text-diagnostics ds opts)))
    (is (str/includes? (main/format-diagnostic (first ds)) "which keys select-keys retains from selector ks"))
    (is (str/includes? (main/format-diagnostic (assoc-in (first ds) [:unknown-origin :reason] :future-origin))
                       "the type could not be determined here (future-origin)"))))

(deftest language-server-selects-enclosing-forms-without-project-checks
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-select" (make-array FileAttribute 0))))
        file (io/file root "client.clj")
        doc {:uri (str (.toUri (.toPath file)))}
        text "[\"😀\" (inc 1)]\n(def ^String sample \"ok\")\n("
        point (fn [line col] {:line line :character col})
        request (fn [id positions]
                  {:method "textDocument/selectionRange" :id id
                   :params {:textDocument doc :positions positions}})
        messages [{:id "init" :method "initialize" :params {:capabilities {}}}
                  {:method "textDocument/didOpen" :params {:textDocument (assoc doc :version 1 :text text)}}
                  (request 1 [(point 0 7) (point 0 10) (point 0 14) (point 1 7)])
                  (request 2 nil)
                  (request 3 [(point -1 0)])
                  {:method "textDocument/didChange"
                   :params {:textDocument (assoc doc :version 2) :contentChanges [{:text "(inc 11)"}]}}
                  (request 4 [(point 0 6)])
                  {:method "textDocument/didClose" :params {:textDocument doc}}
                  (request 5 [(point 0 6)])
                  {:id "end" :method "shutdown"} {:method "exit"}]
        wire (apply str (map #(lsp-frame (json/write-str (assoc % :jsonrpc "2.0"))) messages))
        input (ByteArrayInputStream. (.getBytes wire StandardCharsets/UTF_8))
        output (ByteArrayOutputStream.)
        path (fn [line & spans]
               (reduce (fn [parent [a b]]
                         (cond-> {:range {:start (point line a) :end (point line b)}}
                           parent (assoc :parent parent))) nil spans))]
    (try
      (spit file "[false true]")
      (with-redefs [check/check-files (fn [& _] (throw (AssertionError. "unexpected check")))]
        (is (zero? (#'main/lsp! (str root) nil {} true input output))))
      (let [turns (into {} (map #(let [response (json/read-str % :key-fn keyword)] [(:id response) response]))
                        (rest (str/split (.toString output StandardCharsets/UTF_8) #"Content-Length: \d+\r\n\r\n")))]
        (is (true? (get-in turns ["init" :result :capabilities :selectionRangeProvider])))
        (is (= [(path 0 [0 14] [6 13] [7 10]) (path 0 [0 14] [6 13])
                (path 0 [14 14]) (path 1 [0 25] [5 12])]
               (:result (turns 1))))
        (is (= -32602 (get-in turns [2 :error :code]) (get-in turns [3 :error :code])))
        (is (= [(path 0 [0 8] [5 7])] (:result (turns 4))))
        (is (= [(path 0 [0 12])] (:result (turns 5)))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest single-document-diagnostics-retain-later-declarations-and-isolate-workspace-results
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-prefix" (make-array FileAttribute 0))))
        client (io/file root "src/a.clj")
        provider (io/file root "src/z.clj")
        path (.getPath client)
        uri (str (.toUri (.toPath client)))
        server (with-redefs [lsp/serve! (fn [_ _ opts] opts)]
                 (#'main/lsp! root nil {} true nil nil))
        state {:root root :phase :ready :documents {}}
        pull (fn [] (-> (#'lsp/document-diagnostics state server {"textDocument" {"uri" uri}})
                        second :items))
        all #((:diagnostics server) root {})
        calls (atom [])
        run check/check-files]
    (try
      (io/make-parents client)
      (spit client "(ns a (:require [z :as z])) (inc (z/value))")
      (spit provider "(ns z) (defn value [] 1) (inc :bad)")
      (doseq [i (range 31)]
        (spit (io/file root (str "src/m" i ".clj")) (str "(ns m" i ")")))
      (with-redefs-fn {#'incremental/cache-classloader? (constantly true)
                       #'incremental/classpath-inputs (constantly [])
                       #'check/check-files (fn [files opts]
                                             (swap! calls conj (::check/diagnostic-limit opts))
                                             (run files opts))}
        (fn []
          (is (empty? (pull)))
          (is (empty? (pull)))
          (is (= [1] @calls))
          (is (= ["src/z.clj"] (mapv :file (all))))
          (is (empty? (pull)))
          (is (= [1 nil] @calls))
          (spit provider "(ns z) (defn value [] \"bad\") (inc :bad)")
          (is (= ["TSP2345"] (mapv :code (pull))))
          (is (= ["src/a.clj" "src/z.clj"] (mapv :file (all))))
          (is (= [1 nil 1 nil] @calls))
          (is (= (all) ((:diagnostics-for server) path root {})))
          (spit provider "(ns z) (defn value [] 1) (inc :another)")
          (is (empty? (pull)))
          ;; A new document outside the prefix should fill the workspace once.
          (let [other (.getCanonicalPath (io/file root "src/m2.clj"))]
            (is (= (last ((:diagnostics-for server) other root {})) (last (all))))
            (is (= [1 nil 1 nil 1 nil] @calls)))))
      (finally (doseq [f (reverse (file-seq root))] (.delete f))))))

(deftest diagnostic-prefix-covers-later-path-aliases
  (let [attrs (make-array FileAttribute 0)
        root (.toRealPath (Files/createTempDirectory "typespec-prefix-link" attrs)
                          (make-array java.nio.file.LinkOption 0))
        path (.resolve root "a.clj")
        alias (.resolve root "z.clj")
        files [{:file (str path)} {:file (str alias)} {:file (str (.resolve root "zz.clj"))}]]
    (try
      (when (.supportsFileAttributeView (Files/getFileStore root) "posix")
        (spit (.toFile path) "(ns a)")
        (let [large (into (into [(first files)] (repeat 700 (last files)))
                          (cons (second files) (repeat 160 (last files))))]
          (is (= 1 (#'main/diagnostic-prefix files (str path))))
          (is (= 1 (#'main/diagnostic-prefix large (str path))))
          (Files/createSymbolicLink alias path attrs)
          (is (= 702 (#'main/diagnostic-prefix large (str path))))
          (is (= 2 (#'main/diagnostic-prefix files (str path))))
          (let [checks (atom 0)]
            (binding [cancellation/*requested?* #(> (swap! checks inc) 64)]
              (is (thrown-with-msg? clojure.lang.ExceptionInfo #"request canceled"
                                    (#'main/diagnostic-prefix large (str path)))))))
        (is (nil? (#'main/diagnostic-prefix (pop files) (str path)))))
      (finally (doseq [p [alias path root]] (Files/deleteIfExists p))))))

(deftest language-server-diagnostics-retain-complete-forms-before-a-reader-error
  (let [root (.toFile (Files/createTempDirectory "typespec-buffer-recovery" (make-array FileAttribute 0)))
        file (io/file root "src/a.clj")
        cache (atom nil)
        session (#'main/session-opts {::main/diagnostic-cache cache ::main/capture-sources true
                                     ::check/diagnostics-only true})
        pull (fn [text]
               (let [snapshot (edits/source-snapshot (.getBytes ^String text StandardCharsets/UTF_8))]
                 (main/run-check root nil (assoc session ::main/source-buffers {"src/a.clj" snapshot}))))
        codes #(mapv (juxt :file :code (comp :row :pos)) (:diagnostics %))
        clean "(ns a)\n(defn value [] 1)\n(inc 2)\n"
        broken "(ns a)\n(defn value [] \"text\")\n(inc :bad)\n"]
    (try
      (io/make-parents file)
      (spit file clean)
      (spit (io/file root "src/b.clj") "(ns b (:require [a :as a]))\n(inc (a/value))")
      (is (empty? (codes (pull clean))))
      (let [unclosed (pull (str clean "(defn"))]
        (is (= [["src/a.clj" "TSP9005" 4]] (codes unclosed)))
        (is (= {:status :partial :found 2 :read 1 :files ["src/b.clj"]}
               (dissoc (:source-coverage unclosed) :gaps))))
      (doseq [suffix ["(defn" "{:bad}\n(inc :later)" "#\"[abc\"\n(inc :later)"]]
        (is (= [["src/a.clj" "TSP2345" 3] ["src/a.clj" "TSP9005" 4] ["src/b.clj" "TSP2345" 2]]
               (codes (pull (str broken suffix))))))
      (is (= [["src/a.clj" "TSP2345" 3] ["src/b.clj" "TSP2345" 2]] (codes (pull broken))))
      (is (empty? (codes (pull clean))))
      (let [fixable (str clean "(defn label [f] (when (instance? java.io.File f) (.getName f)))\n")
            fix #(first (filter edits/safe-fix (:diagnostics (pull %))))
            partial (fix (str fixable "("))]
        (is (some? partial))
        (is (nil? (:file-sha partial)))
        (is (some? (:file-sha (fix fixable)))))
      (spit file (str broken "(defn"))
      (is (= [["src/a.clj" "TSP9005" 4] ["src/b.clj" "TSP210-01" 2]]
             (codes (main/run-check root nil {}))))
      (finally (doseq [f (reverse (file-seq root))] (.delete f))))))

(deftest editor-reuses-decoded-input-only-for-matching-bytes
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-utf8" (make-array FileAttribute 0))))
        client (io/file root "src/a.clj")
        provider (io/file root "src/b.clj")
        good "(ns b) (defn n [] 11)"
        bad  "(ns b) (defn n [] :x)"
        server (with-redefs [lsp/serve! (fn [_ _ opts] opts)]
                 (#'main/lsp! root nil {} true nil nil))
        pull #((:diagnostics server) root {})
        decode edits/source-snapshot
        decoded (atom [])]
    (try
      (io/make-parents client)
      (spit client "(ns a (:require [b :as b])) (inc (b/n))")
      (spit provider good)
      (is (empty? (pull)))
      (let [stamp (.lastModified provider)]
        (with-redefs [edits/source-snapshot
                      (fn [& args]
                        (let [snapshot (apply decode args)]
                          (swap! decoded conj (:text snapshot))
                          snapshot))]
          (is (empty? (pull)))
          (is (empty? @decoded))
          (spit provider bad)
          (is (.setLastModified provider stamp))
          (is (= ["TSP2345"] (mapv :code (pull))))
          (is (= [bad] @decoded))
          (is (= ["TSP2345"] (mapv :code (pull))))
          (is (= [bad] @decoded))
          (spit provider good)
          (is (empty? (pull)))
          (is (= [bad good] @decoded))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest editor-classpath-prefetch-is-request-local-and-preserves-failures
  (let [cp (atom ["library-a"])
        inputs [{:file "a.clj" :sha256 "one"}]
        key-for #(incremental/diagnostic-session-key "." inputs {} {} %)
        request #(incremental/with-session-classpath key-for)]
    (with-redefs-fn
      {#'incremental/cache-classloader? (constantly true)
       #'incremental/classpath-inputs
       (fn []
         (cancellation/checkpoint!)
         (if-let [paths @cp] paths (throw (java.io.IOException. "unreadable classpath"))))}
      (fn []
        (let [original (request)]
          (is (some? original))
          (is (= original (incremental/diagnostic-session-key "." inputs {} {})))
          (reset! cp ["library-b"])
          (is (not= original (request)))
          (reset! cp nil)
          (is (nil? (request)))
          (binding [cancellation/*requested?* (constantly true)]
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"request canceled" (request))))
          (reset! cp ["library-a"])
          (is (= original (request))))))))

(deftest editor-session-keys-preserve-order-paths-and-field-boundaries
  (with-redefs-fn
    {#'incremental/cache-classloader? (constantly true)
     #'incremental/classpath-inputs (constantly [])}
    (fn []
      (let [a {:file "src/α.clj" :sha256 "xyz"}
            b {:file "src/β.clj" :sha256 "xyz"}
            key-for #(incremental/diagnostic-session-key "." % {} {})
            k (key-for [a b])]
        (is (some? k))
        (is (= k (key-for [(assoc a :text "ignored") b])))
        (is (not= k (key-for [b a])))
        (is (not= k (key-for [a a])))
        (is (not= k (key-for [a (assoc b :sha256 "xyZ")])))
        (is (not= k (key-for [a {:file "src/β.cljx" :sha256 "yz"}])))
        (is (nil? (key-for [a (dissoc b :sha256)])))
        (is (nil? (key-for [(assoc a :file (str/join (repeat 65536 "a")))])))))))

(deftest undo-restores-only-a-matching-document-and-checks-workspace-again
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-undo" (make-array FileAttribute 0))))
        file (io/file root "src/a.clj")
        provider (io/file root "src/z.clj")
        path (.getPath file)
        server (with-redefs [lsp/serve! (fn [_ _ opts] opts)]
                 (#'main/lsp! root nil {} true nil nil))
        calls (atom 0)
        check-files check/check-files
        cp (atom ["one"])
        pull #(mapv :code ((:diagnostics-for server) path root {}))]
    (try
      (io/make-parents file)
      (spit file "(ns a (:require [z :as z])) (inc (z/value))")
      (spit provider "(ns z) (defn value [] 1) (inc :bad)")
      (doseq [i (range 31)]
        (spit (io/file root (str "src/m" i ".clj")) (str "(ns m" i ")")))
      (with-redefs-fn {#'incremental/cache-classloader? (constantly true)
                       #'incremental/classpath-inputs (fn [] @cp)
                       #'check/check-files (fn [files opts]
                                             (swap! calls inc)
                                             (check-files files opts))}
        (fn []
          (is (empty? (pull)))
          (spit provider "(ns z) (defn value [] :x) (inc :bad)")
          (is (= ["TSP2345"] (pull)))
          (spit provider "(ns z) (defn value [] 1) (inc :bad)")
          (is (empty? (pull)))
          (is (= 2 @calls))
          (spit provider "(ns z) (defn value [] :x) (inc :bad)")
          (is (= ["TSP2345"] (pull)))
          (is (= 2 @calls))
          (spit provider "(ns z) (defn value [] 1) (inc :bad)")
          (reset! cp ["two"])
          (is (empty? (pull)))
          (is (= 3 @calls))
          (is (= ["src/z.clj"] (mapv :file ((:diagnostics server) root {}))))
          (is (= 4 @calls))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest undo-history-is-bounded-and-revalidates-document-links
  (let [attrs (make-array FileAttribute 0)
        root (.toRealPath (Files/createTempDirectory "typespec-undo-links" attrs)
                          (make-array java.nio.file.LinkOption 0))
        path (.resolve root "a.clj")
        alias (.resolve root "z.clj")
        issue {:file "a.clj" :message "bad"}
        report {:diagnostics [issue (assoc issue :file "z.clj")]}
        entries (reduce #(#'main/remember-document %1 (str path) "a.clj" {:key %2 :report report})
                        nil (range 8))
        restore #(#'main/restored-document (.toFile root) (str path) % nil entries)]
    (try
      (is (= 4 (count entries)))
      (is (nil? (restore 3)))
      (is (= {:diagnostics [issue]} (restore 4)))
      (is (nil? (#'main/remember-document nil (str path) "a.clj"
                                           {:report {:diagnostics (repeat 257 issue)}})))
      (when (.supportsFileAttributeView (Files/getFileStore root) "posix")
        (spit (.toFile path) "(inc :bad)")
        (Files/createSymbolicLink alias path attrs)
        (is (nil? (restore 4))))
      (finally (doseq [p [alias path root]] (Files/deleteIfExists p))))))

(deftest editing-trailing-expressions-reuses-only-an-unchanged-project-prefix
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-earlier" (make-array FileAttribute 0))))
        early (io/file root "src/a.clj")
        target (io/file root "src/z.clj")
        path (.getPath target)
        base "(ns z (:require [a :as a]))\n(defn value [] 1)\n(inc (a/value))\n"
        cache (atom nil)
        opts (#'main/session-opts {::main/diagnostic-cache cache ::main/diagnostic-path path
                                  ::main/capture-sources true ::check/diagnostics-only true})
        cp (atom ["one"])
        checked (atom [])
        check-bodies @#'check/check-files-parallel!
        pull (fn [text]
               (reset! checked [])
               (spit target text)
               (mapv (juxt :file :code) (:diagnostics (main/run-check root nil opts))))
        parallel? (> (.availableProcessors (Runtime/getRuntime)) 1)]
    (try
      (io/make-parents early)
      (spit early "(ns a (:require [z :as z])) (defn value [] 2) (inc (z/value))")
      (doseq [i (range 62)]
        (spit (io/file root (str "src/m" i ".clj")) (str "(ns m" i ")")))
      (with-redefs-fn {#'incremental/cache-classloader? (constantly true)
                       #'incremental/classpath-inputs (fn [] @cp)
                       #'check/check-files-parallel! (fn [files env opts-for]
                                                      (swap! checked into (map :file files))
                                                      (check-bodies files env opts-for))}
        (fn []
          (is (empty? (pull base)))
          (is (= 64 (count @checked)))
          (is (= [["src/z.clj" "TSP2345"]] (pull (str base "(inc (:x {:x \"bad\"}))"))))
          (when parallel? (is (= [path] @checked)))
          (is (empty? (pull (str base "(inc (get {:x 1} :x))"))))
          (when parallel? (is (= [path] @checked)))
          (is (empty? (pull (str base "(let [x 1 y (inc x)] (let [x y] (inc x)))"))))
          (when parallel? (is (= [path] @checked)))
          (is (= [["src/z.clj" "TSP2345"]]
                 (pull (str base "(let [{:keys [n]} {:n :bad} [x] [n]] (inc x))"))))
          (when parallel? (is (= [path] @checked)))
          (is (empty? (pull (str base "(let [x (a/value)] (inc x))"))))
          (is (= 64 (count @checked)))
          (is (empty? (pull (str base "(let [inc :x] (inc {:x 2}))"))))
          (is (= 64 (count @checked)))
          (is (empty? (pull (str base "(let [{:keys [x] :or {x (a/value)}} {}] (inc x))"))))
          (is (= 64 (count @checked)))
          (let [changed (str/replace base "[] 1" "[] :x")]
            (is (= [["src/a.clj" "TSP2345"]] (pull changed)))
            (is (= 64 (count @checked)))
            (is (= [["src/a.clj" "TSP2345"]] (pull (str changed "(inc 1)"))))
            (when parallel? (is (= [path] @checked)))
            (is (= [["src/a.clj" "TSP2345"]] (pull (str changed "(a/value)"))))
            (is (= 64 (count @checked))))
          (spit early "(ns a) (defn value [] :wrong)")
          (is (= [["src/z.clj" "TSP2345"]] (pull base)))
          (is (= 64 (count @checked)))
          (reset! cp ["two"])
          (is (= [["src/z.clj" "TSP2345"]] (pull (str base "(inc 2)"))))
          (is (= 64 (count @checked)))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest fixed-function-body-edits-recheck-the-definition-and-protect-caller-proofs
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-signature" (make-array FileAttribute 0))))
        caller (io/file root "src/a.clj")
        target (io/file root "src/z.clj")
        path (.getPath target)
        opts (#'main/session-opts {::main/diagnostic-cache (atom nil) ::main/diagnostic-path path
                                  ::main/capture-sources true ::check/diagnostics-only true})
        checked (atom [])
        run @#'check/check-files-parallel!
        pull (fn [ret body]
               (reset! checked [])
               (spit target (str "(ns z)\n(defn value {:t/sig '[int? :-> " ret "]} [x] " body ")"))
               (let [actual (:diagnostics (main/run-check root nil opts))
                     expected (:diagnostics (main/run-check root nil {::check/diagnostics-only true}))]
                 (is (= expected actual))
                 (mapv (juxt :file :code) actual)))]
    (try
      (io/make-parents caller)
      (spit caller "(ns a (:require [z :as z])) (inc (z/value 1))")
      (doseq [i (range 62)]
        (spit (io/file root (str "src/m" i ".clj")) (str "(ns m" i ")")))
      (with-redefs-fn {#'incremental/cache-classloader? (constantly true)
                       #'incremental/classpath-inputs (constantly [])
                       #'check/check-files-parallel! (fn [files env opts-for]
                                                      (swap! checked into (map :file files))
                                                      (run files env opts-for))}
        (fn []
          (is (empty? (pull "int?" "(inc x)")))
          (is (= 64 (count @checked)))
          (is (= [["src/z.clj" "TSP2322"]] (pull "int?" "(str x)")))
          (when (> (.availableProcessors (Runtime/getRuntime)) 1)
            (is (= [path] @checked)))
          (is (empty? (pull "int?" "(let [y (inc x)] (inc y))")))
          (when (> (.availableProcessors (Runtime/getRuntime)) 1)
            (is (= [path] @checked)))
          (is (= [["src/z.clj" "TSP2322"]] (pull "int?" "(let [y (inc x)] (str y))")))
          (when (> (.availableProcessors (Runtime/getRuntime)) 1)
            (is (= [path] @checked)))
          (is (= [["src/a.clj" "TSP2345"]] (pull "string?" "(str x)")))
          (is (= 64 (count @checked)))
          (is (= [["src/a.clj" "TSP2345"]] (pull "boolean?" "(some? x)")))
          (is (= [["src/a.clj" "TSP2345"]] (pull "boolean?" "(nil? x)")))
          (is (= 64 (count @checked)))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest document-views-reuse-only-the-same-earlier-bodies
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-view" (make-array FileAttribute 0))))
        early (io/file root "src/a.clj")
        file (.getPath (io/file root "src/z.clj"))
        views (#'main/session-opts {::main/capture-sources true ::main/view-prefix (atom nil)})
        session (assoc views ::main/document-cache (atom nil))
        completions (assoc views ::main/completion-cache (atom nil))
        header (str "(ns z (:require [a :as a] " (str/join " " (map #(str "[m" % "]") (range 62))) "))\n"
                    "(a/value)\n")
        checked (atom [])
        check-bodies @#'check/check-files-parallel!
        query (fn [tail row col]
                (reset! checked [])
                (let [text (str header tail)
                      buffer (edits/source-snapshot (.getBytes text StandardCharsets/UTF_8))]
                  (:type (#'main/editor-hover session root [] {file buffer} file row col))))
        complete (fn [key]
                   (reset! checked [])
                   (let [line (str "(get {:id 1 :name 2} " key)
                         text (str header line ")")
                         buffer (edits/source-snapshot (.getBytes text StandardCharsets/UTF_8))]
                     (mapv :label (#'main/editor-key-completion completions root [] {file buffer} file 3
                                                               (inc (count line))))))
        cp (atom ["one"])]
    (try
      (io/make-parents early)
      (spit early "(ns a) (defn value [] 1)")
      (doseq [i (range 62)]
        (spit (io/file root (str "src/m" i ".clj")) (str "(ns m" i ")")))
      (with-redefs-fn {#'incremental/cache-classloader? (constantly true)
                       #'incremental/classpath-inputs (fn [] @cp)
                       #'check/check-files-parallel! (fn [files env opts-for]
                                                      (swap! checked into (map :file files))
                                                      (check-bodies files env opts-for))}
        (fn []
          (is (= "int?" (query "(inc 7)" 2 1)))
          (is (= 63 (count @checked)))
          (is (= [":id"] (complete ":i")))
          (is (empty? @checked))
          (is (= "\"oops\"" (query "(inc \"oops\")" 3 6)))
          (is (empty? @checked))
          (is (= "int?" (query "(inc 7)" 2 1)))
          (is (empty? @checked))
          (spit early "(ns a) (defn value [] \"changed\")")
          (is (= [":name"] (complete ":n")))
          (is (= 63 (count @checked)))
          (is (= "string?" (query "(inc 8)" 2 1)))
          (is (empty? @checked))
          (is (= [":id"] (complete ":i")))
          (is (empty? @checked))
          (reset! cp ["modified"])
          (is (= [":name"] (complete ":n")))
          (is (= 63 (count @checked)))
          (reset! cp ["two"])
          (is (= "string?" (query "(inc 9)" 2 1)))
          (is (= 63 (count @checked)))
          (is (= "string?" (query "(defn changed [] :new)" 2 1)))
          (is (= 63 (count @checked)))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest focusing-text-keeps-project-contracts-and-gates
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-focus" (make-array FileAttribute 0))))
        client (io/file root "src/app/view.clj")
        sibling (io/file root "src/apps/list.clj")
        run (fn [& flags]
              (let [[opts args] (#'main/parse-args (into ["src"] flags))
                    status (volatile! nil)
                    text (with-out-str (vreset! status (#'main/check-cli root args opts {} nil)))]
                [@status text]))]
    (try
      (io/make-parents client)
      (io/make-parents sibling)
      (spit (io/file root "src/schema.clj") "(ns schema) (defn label {:t/sig '[string? :-> string?]} [s] s)")
      (spit client "(ns app.view (:require [schema :as s])) (s/label \"ok\")")
      (spit sibling "(ns apps.list) (inc :oops)")
      (let [[status text] (run "--focus" "src/app/")]
        (is (= 1 status))
        (is (str/includes? text "Matched 0 of 1"))
        (is (str/includes? text "Found 3, read 3."))
        (is (not (str/includes? text "TSP2345"))))
      (spit client "(ns app.view (:require [schema :as s])) (s/label 1) (s/label 2) (defn f [x] (s/label x))")
      (let [[status text] (run "--focus" "src/./app" "--errors-only")]
        (is (= 1 status))
        (is (str/includes? text "Matched 2 of 4"))
        (is (str/includes? text "1 is not assignable to string?"))
        (is (not (str/includes? text ":oops"))))
      (is (str/includes? (second (run "--focus" (str client) "--origin" "untyped-parameter")) "Matched 1 of 4"))
      (let [text (second (run "--summary" "--focus" "src/app" "--focus" (str sibling) "--focus" (str client)))]
        (is (str/includes? text "Matched 4 of 4"))
        (is (re-find #"(?s)Errors in 2 files.*2  src/app/view.clj.*1  src/apps/list.clj.*Errors by code" text)))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest summary-ranks-up-to-five-files-after-filtering
  (let [ds (mapv #(hash-map :file (str % ".clj") :code "TSP2345" :severity :error
                             :message "wrong" :pos {:row 1 :col 2}) [6 5 4 3 2 1 6])
        text (with-out-str (#'main/print-diagnostic-summary ds false))]
    (is (re-find #"(?s)Errors in 6 files.*2  6.clj.*1  1.clj.*1  2.clj.*1  3.clj.*1  4.clj" text))
    (is (not (str/includes? text "5.clj")))
    (is (not (str/includes? (with-out-str (#'main/print-diagnostic-summary [(first ds)] true)) "--focus")))))

(deftest trailing-edits-reuse-guard-proofs-only-while-the-definitions-match
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-editor-guards" (make-array FileAttribute 0))))
        early (io/file root "src/a.clj")
        path (.getPath (io/file root "src/z.clj"))
        opts (#'main/session-opts {::main/diagnostic-cache (atom nil) ::main/diagnostic-path path
                                  ::main/capture-sources true ::check/diagnostics-only true})
        cp (atom ["one"])
        calls (atom 0)
        compile-guards @#'check/compile-guards
        valid (str "(ns z)\n(defn text? {:t/guard '{:type string? :mode :checked}} [x] (string? x))\n")
        invalid (str/replace valid "(string? x)" "(number? x)")
        pull (fn [body tail]
               (let [buffer (edits/source-snapshot (.getBytes (str body tail) StandardCharsets/UTF_8))
                     query {::check/diagnostics-only true ::main/source-buffers {path buffer}}
                     expected (main/run-check root [] query)
                     _ (reset! calls 0)
                     actual (main/run-check root [] (merge opts query))]
                 (is (= (select-keys expected [:diagnostics :trust]) (select-keys actual [:diagnostics :trust])))
                 (mapv :code (:diagnostics actual))))]
    (try
      (io/make-parents early)
      (spit early "(ns a (:require [z :as z])) (defn read-text [x] (when (z/text? x) (subs x 1)))")
      (doseq [i (range 62)]
        (spit (io/file root (str "src/m" i ".clj")) (str "(ns m" i ")")))
      (with-redefs-fn {#'incremental/cache-classloader? (constantly true)
                       #'incremental/classpath-inputs (fn [] @cp)
                       #'check/compile-guards (fn [env opts cache]
                                                (swap! calls inc)
                                                (compile-guards env opts cache))}
        (fn []
          (is (empty? (pull valid "(inc 1)")))
          (is (= 1 @calls))
          (is (= ["TSP2345"] (pull valid "(inc :bad)")))
          (is (zero? @calls))
          (is (empty? (pull valid "(let [x 3] (inc x))")))
          (is (zero? @calls))
          (is (= ["TSP2345"] (pull valid "(let [x :wrong] (inc x))")))
          (is (zero? @calls))
          (is (some #{"TSP250-01"} (pull invalid "(inc 1)")))
          (is (= 1 @calls))
          (is (some #{"TSP250-01"} (pull invalid "(inc 2)")))
          (is (zero? @calls))
          (is (empty? (pull valid "(inc 3)")))
          (is (= 1 @calls))
          (spit early "(ns a) (defn other? [x] (string? x))")
          (is (empty? (pull valid "(inc 4)")))
          (is (= 1 @calls))
          (reset! cp ["two"])
          (is (empty? (pull valid "(inc 5)")))
          (is (= 1 @calls))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest first-document-reuses-guard-proofs-without-retaining-body-results
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-first-guard" (make-array FileAttribute 0))))
        path (.getPath (io/file root "src/a.clj"))
        guard (io/file root "src/z.clj")
        report (atom nil)
        view-prefix (atom nil)
        session (#'main/session-opts {::main/capture-sources true})
        opts (assoc session ::main/diagnostic-cache report ::main/diagnostic-path path ::check/diagnostics-only true)
        views (assoc session ::main/view-prefix view-prefix ::main/document-cache (atom nil))
        calls (atom 0)
        compile-guards @#'check/compile-guards
        query (fn [text]
                (reset! calls 0)
                (let [source (str "(ns a (:require [z :as z]))\n"
                                  "(defn read-value [x] (when (z/text? x) (subs x 1)))\n" text)
                      buffers {path (edits/source-snapshot (.getBytes source StandardCharsets/UTF_8))}
                      issues (:diagnostics (main/run-check root [] (assoc opts ::main/source-buffers buffers)))
                      label (:type (#'main/editor-hover views root [] buffers path 3 6))]
                  [(mapv :code issues) label @calls]))]
    (try
      (io/make-parents guard)
      (spit guard "(ns z) (defn text? [x] (string? x))")
      (doseq [i (range 62)]
        (spit (io/file root (str "src/m" i ".clj")) (str "(ns m" i ")")))
      (with-redefs-fn {#'incremental/cache-classloader? (constantly true)
                       #'incremental/classpath-inputs (constantly [])
                       #'check/compile-guards (fn [env opts cache]
                                                (swap! calls inc)
                                                (compile-guards env opts cache))}
        (fn []
          (is (= [[] "1" 2] (query "(inc 1)")))
          (is (= [["TSP2345"] ":wrong" 0] (query "(inc :wrong)")))
          (doseq [entry [(:prefix @report) @view-prefix]]
            (is (contains? (get-in entry [:guard-result :guards]) 'z/text?))
            (is (not (contains? entry :returns))))
          (spit guard "(ns z) (defn text? [x] (number? x))")
          (is (= [["TSP2345"] "2" 2] (query "(inc 2)")))
          (is (= [["TSP2345"] "3" 0] (query "(inc 3)")))))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest signature-help-follows-checked-arguments-for-equal-arities
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-overload" (make-array FileAttribute 0))))
        file (.getCanonicalPath (io/file root "src/overloads.clj"))
        session (#'main/session-opts {::main/capture-sources true ::main/signature-cache (atom nil)})
        cached (assoc session ::main/document-cache (atom nil))
        header "(ns overloads)\n(defn choose {:t/sig '([int? :-> int?] [string? :-> string?] [int? int? :-> int?] [string? int? :-> string?])} ([x] x) ([x y] x))\n"
        forms ["(choose |1)" "(choose |\"abc\")" "(let [v \"abc\"] (choose |v))"
               "(choose |:wrong)" "(choose \"abc\" |)" "(choose 1 |2)" "(inc |1.5)"
               "(defn unknown [v] (choose |v))" "(-> \"abc\" (choose |2))" "(->> 2 (choose |\"abc\"))"]
        source (str header (str/join "\n" (map #(str/replace % "|" "") forms)))
        query (fn [session source i]
                (let [snapshot (edits/source-snapshot (.getBytes ^String source StandardCharsets/UTF_8))]
                  (#'main/editor-signature session root nil {file snapshot} file
                                           (+ 3 i) (inc (str/index-of (forms i) "|")) true)))]
    (try
      (doseq [view [session cached]]
        (let [calls (mapv #(query view source %) (range (count forms)))]
          (is (= [0 1 1 0 2 2 2 0 3 3] (mapv :activeSignature calls)))
          (is (= [0 0 0 0 1 1 0 0 1 0] (mapv :activeParameter calls)))
          (is (= (:signatures (calls 0)) (:signatures (calls 1)))))
        (is (= 0 (:activeSignature (query view (str/replace source "\"abc\"" "2") 1))))
        (is (= 1 (:activeSignature (query view source 1)))))
      (finally (doseq [entry (reverse (file-seq root))] (.delete entry))))))

(deftest summary-groups-shared-error-notes-by-distinct-use-sites
  (let [note {:file "contract.clj" :pos {:row 3 :col 11} :message "this expression can produce nil"}
        problem (fn [i] {:file "sample.clj" :pos {:row i :col 10} :severity :error
                         :code "TSP2531" :message "n may be nil" :related [note note]})
        render #(with-out-str (#'main/print-diagnostic-summary % true))
        one [(problem 4) (problem 4) (assoc (problem 5) :severity :warning)
             (assoc (problem 6) :code "TSP2345")
             (assoc (problem 7) :related [(assoc note :schema-pointer "/other")])]]
    (is (not (str/includes? (render one) "Shared error notes")))
    (is (not (str/includes? (render one) "Shared warning notes")))
    (is (str/includes? (render (conj one (problem 5) (problem 6)))
                       "3  TSP2531  contract.clj:3:11  this expression can produce nil"))
    (let [sites (for [k (range 6 0 -1) n [1 2]]
                  (assoc (problem n) :related [(assoc note :schema-pointer (str "/" k))]))
          section (last (str/split (render sites) #"Shared error notes"))]
      (is (= (mapv #(str "JSON pointer #/" %) (range 1 6))
             (re-seq #"JSON pointer #/\d+" section)))
      (let [both (render (concat sites (map #(assoc % :severity :warning) sites)))]
        (is (= 2 (count (re-seq #"Shared (?:error|warning) notes" both))))
        (is (= 10 (count (re-seq #"2  TSP2531  contract.clj:3:11" both))))))))

(deftest shared-warning-notes-count-only-distinct-visible-uses
  (let [root (.toFile (Files/createTempDirectory "typespec-warning-notes" (make-array FileAttribute 0)))
        run (fn [expr & flags]
              (let [source (str "(ns sample)\n(defn choose [p x y]\n  (let [n (if p x y) alias n]\n"
                                "    [(inc n) (dec " expr ")]))")
                    input (ByteArrayInputStream. (.getBytes source StandardCharsets/UTF_8))
                    [opts args] (#'main/parse-args (into ["--stdin" "sample.clj" "--summary"] flags))
                    status (volatile! nil)
                    text (with-out-str (vreset! status (#'main/check-cli root args opts {} input)))]
                [@status text]))]
    (try
      (.mkdir (io/file root "src"))
      (let [[status text] (run "alias" "--origin" "unknown")]
        (is (= 0 status))
        (is (str/includes? text "Shared warning notes."))
        (is (str/includes? text "2  TSP210-01  sample.clj:3:11  this expression supplies the local value"))
        (is (str/includes? text "2 diagnostic(s) with unknown origin"))
        (is (= text (second (run "alias" "--related" "sample.clj:3:11")))))
      (is (not (str/includes? (second (run "1")) "Shared warning notes.")))
      (is (not (str/includes? (second (run "alias" "--errors-only")) "Shared warning notes.")))
      (let [[status text] (run ":bad" "--origin" "unknown")]
        (is (= 1 status))
        (is (str/includes? text "Matched 1 of 2"))
        (is (not (str/includes? text "Shared warning notes."))))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest related-sites-select-consequences-across-files
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "typespec-related" (make-array FileAttribute 0))))
        library (io/file root "lib.clj")
        run (fn [& flags]
              (let [[opts args] (#'main/parse-args (into ["."] flags))
                    status (volatile! nil)
                    text (with-out-str (vreset! status (#'main/check-cli root args opts {} nil)))]
                [@status text]))]
    (try
      (spit library "(ns lib)
(defn pick [row] (if (:active row) (first (:items row)) (first (:other row))))
(defn score [text]
  (let [n (parse-long text)]
    [(inc n) (dec n)]))")
      (spit (io/file root "a.clj") "(ns a (:require [lib :as l])) (inc (l/pick {}))")
      (spit (io/file root "b.clj") "(ns b (:require [lib :as l])) (dec (l/pick {})) (inc :other)")
      (let [[status text] (run "--related" "./lib.clj:2:13")]
        (is (= 1 status))
        (is (str/includes? text "Matched 2 of 6"))
        (is (str/includes? text "3 error(s), 3 warning(s)."))
        (is (str/includes? text "a.clj:1:"))
        (is (str/includes? text "b.clj:1:"))
        (is (not (str/includes? text "TSP2345"))))
      (let [[status text] (run "--related" "lib.clj:2:14")]
        (is (= 1 status))
        (is (str/includes? text "Matched 0 of 6")))
      (is (str/includes? (second (run "--related" "lib.clj:2:13" "--focus" "b.clj"
                                      "--origin" "untyped-parameter")) "Matched 1 of 6"))
      (is (str/includes? (second (run "--related" (str library ":4:11") "--errors-only"
                                      "--code" "TSP2531" "--summary")) "Matched 2 of 6"))
      (is (str/includes? (second (run "--related" "lib.clj:2:13" "--related" "lib.clj:4:11"
                                      "--related" "lib.clj:2:13")) "Matched 4 of 6"))
      (finally (run! #(.delete %) (reverse (file-seq root)))))))

(deftest related-sites-use-the-note-location-and-fallback-file
  (let [note {:pos {:row 2 :col 3}}
        ds [{:file "a.clj" :pos (:pos note)}
            {:file "a.clj" :related [note note]}
            {:file "a.clj" :related [(assoc note :file "classpath:spec/api.json")]}]
        select (fn [value]
                 (#'main/select-text-diagnostics ds {:root (io/file ".")
                                                     :related-sites #{(#'main/related-location value)}}))]
    (is (= [(second ds)] (select "a.clj:2:3")))
    (is (= [(last ds)] (select "classpath:spec/api.json:2:3")))
    (is (empty? (select "spec/api.json:2:3")))))

(deftest check-ignore-audit-keeps-hidden-findings-separate
  (let [root (.toFile (Files/createTempDirectory "typespec-ignore-cli" (make-array FileAttribute 0)))
        run (fn [source & flags]
              (let [[opts args] (#'main/parse-args (into ["--stdin" "sample.clj"] flags))
                    input (ByteArrayInputStream. (.getBytes ^String source StandardCharsets/UTF_8))
                    status (volatile! nil)
                    out (with-out-str (vreset! status (#'main/check-cli root args opts {} input)))]
                [@status out]))
        source "(ns sample)\n#_(t/ignore TSP2345 \"legacy\") (inc :bad)"
        decoded #(json/read-str (second %) :key-fn keyword)]
    (try
      (.mkdir (io/file root "src"))
      (let [plain (run source "--json")
            audited (run source "--json" "--audit-ignores")
            sarif (run source "--sarif" "--audit-ignores")
            audit (:ignore-audit (decoded audited))]
        (is (= 0 (first plain) (first audited) (first sarif)))
        (is (= (decoded plain) (dissoc (decoded audited) :ignore-audit)))
        (is (= 1 (:used audit) (:directives audit) (get-in (decoded plain) [:trust :ignore])))
        (is (= "TSP2345" (get-in audit [:suppressed 0 :diagnostic :code])))
        (is (= "legacy" (get-in audit [:suppressed 0 :directive :reason])))
        (is (= audit (get-in (decoded sarif) [:runs 0 :properties :ignore-audit])))
        (is (empty? (get-in (decoded sarif) [:runs 0 :results]))))
      (let [[status text] (run source "--summary" "--audit-ignores")]
        (is (= 0 status))
        (is (str/includes? text "0 error(s), 0 warning(s)"))
        (is (re-find #"(?s)Suppressed by t/ignore.*sample.clj:2:\d+  TSP2345" text))
        (is (not (str/includes? (second (run source "--audit-ignores" "--code" "TSP2531")) "TSP2345"))))
      (is (= 1 (first (run (str source "\n(inc :bad)") "--audit-ignores" "--summary"))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--audit-ignores"
                            (#'main/dispatch-command {:audit-ignores true} "coverage" [])))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest test-diagnostics-respect-exception-boundaries
  (let [file (parse/parse-string "src/shared.clj" "(ns shared (:require [clojure.test :as t]))
(try (.length nil) (catch NullPointerException _ nil))
(t/deftest example
  (t/testing \"expected\"
    (t/is (thrown? NullPointerException (inc nil)))
    (t/is (thrown-with-msg? java.lang.NullPointerException #\"x\" (.length nil)))
    (try (.length nil) (catch NullPointerException _ true)))
  (t/is (thrown? IllegalArgumentException (.length nil)))
  (t/is (thrown? NullPointerException (inc \"bad\")))
  (t/is (thrown? NullPointerException (delay (.length nil))))
  (t/is (thrown? NullPointerException (fn [] (.length nil))))
  (t/is (= 1 (inc nil)))
  (try (.length nil) (catch Exception _ nil))
  (try (.length nil) (catch NullPointerException e (throw e)))
  (try (.length nil) (catch NullPointerException _ (.length nil)) (finally (.length nil))))
(.length nil)
(t/is (thrown? NullPointerException (locking nil :ignored)))
(t/is (thrown? NullPointerException @nil))
(t/is (thrown? NullPointerException (inc (parse-long \"bad\"))))
(t/is (thrown? NullPointerException (clojure.string/upper-case nil)))")
        ds (:diagnostics (check/check-files [file] {}))
        selected (fn [kind]
                   (let [[opts] (#'main/parse-args ["--source-kind" kind])]
                     (#'main/select-text-diagnostics ds opts)))
        rows #(mapv (comp :row :pos) %)]
    (is (= [2 16] (rows (selected "source"))) (pr-str ds))
    (is (= [8 9 10 11 12 13 14 15 15] (rows (selected "test"))) (pr-str ds))
    (is (= #{"test"} (set (map (comp :source-kind main/diag->json) (selected "test")))))
    (is (= "source" (:source-kind (main/diag->json (first ds)))))
    (is (thrown? clojure.lang.ExceptionInfo (#'main/parse-args ["--source-kind" "all"])))))

(deftest test-file-classification-and-shadowing
  (let [files [(parse/parse-string "test/app.clj" "(ns app) (try (inc nil) (catch NullPointerException _ 1)) (inc nil)")
               (parse/parse-string "src/other_test.cljc" "(ns other) (inc nil)")
               (parse/parse-string "spec/third.clj" "(ns third-test) (inc nil)")
               (parse/parse-string "src/fourth.clj" "(ns fourth (:require [clojure.test :refer :all]))
(deftest bad (is (= 1 (inc \"bad\"))))")
               (parse/parse-string "src/contest.clj" "(ns contest) (defn is [x] x) (is (inc nil))")]
        ds (:diagnostics (check/check-files files {}))]
    (is (= {"test/app.clj" [:test] "src/other_test.cljc" [:test] "spec/third.clj" [:test]
            "src/fourth.clj" [:test] "src/contest.clj" [:source]}
           (update-vals (group-by :file ds) #(mapv (fn [d] (:source-kind d :source)) %)))
        (pr-str ds))))

(deftest are-checks-each-test-row
  (let [file (parse/parse-string "src/shared.clj" "(ns shared (:require [clojure.test :as t]))
(t/are [x n] (= (inc x) n)
  1 2
  \"bad\" 3
  nil 4)
(t/are [exception x] (thrown? exception (inc x))
  NullPointerException nil
  IllegalArgumentException nil
  NullPointerException \"bad\")
(t/are [x] (thrown-with-msg? NullPointerException #\"x\" (.length x)) nil)
(t/are [x y] (= x 1) 1 (inc nil))
(t/are [] true)
(t/are [x y] (= x y) 1)
(t/are [x] (inc (first x))
  [\"bad\"]
  [\"also bad\"])")
        ds (:diagnostics (check/check-files [file] {}))]
    (is (= [[4 3] [5 3] [8 28] [9 24] [13 1] [15 3] [16 3]]
           (mapv (comp (juxt :row :col) :pos) ds)) (pr-str ds))
    (is (= "TSP2554" (:code (nth ds 4 nil))))
    (is (= 14 (get-in (last ds) [:related 0 :pos :row])))
    (is (every? #(= :test (:source-kind %)) ds))))

(deftest are-reports-missing-template-var-once
  (let [files [(parse/parse-string "src/lib.clj" "(ns lib) (def existing 1)")
               (parse/parse-string "src/app.clj" "(ns app (:require [lib :as l] [clojure.test :refer :all]))
(are [x] (l/missing x)
  1 2 3)
(are [f] (f 1)
  l/missing
  l/missing)")]
        ds (:diagnostics (check/check-files files {}))]
    (is (= [2 5 6] (mapv (comp :row :pos) (filter #(= "TSP2305" (:code %)) ds))) (pr-str ds))))

(deftest lazy-test-flag-requires-an-explicit-assertion
  (let [file (parse/parse-string "src/shared.clj" "(ns shared (:require [clojure.test :as t]))
(defn find-one [xs] (first xs))
(t/deftest example
  (let [seen (atom false)]
    (t/is (= 1 (find-one (lazy-cat [1] (reset! seen true)))))
    (t/is (false? @seen)))
  (let [seen (atom false)]
    (t/is (= 1 (find-one (lazy-cat [1] (reset! seen true)))))
    (t/is (true? @seen)))
  (let [seen (atom false)]
    (t/is (= 1 (count (lazy-cat [1] (reset! seen true)))))
    (t/is (false? @seen)))
  (let [seen (atom false)]
    (t/is (= 1 (find-one (lazy-cat [] (reset! seen true)))))
    (t/is (false? @seen))))")
        ds (:diagnostics (check/check-files [file] {}))]
    (is (= [8 11 14] (mapv (comp :row :pos) ds)) (pr-str ds))))

(deftest expected-npe-does-not-cover-an-unrealized-for
  (let [file (parse/parse-string "lazy_test.clj" "(ns lazy-test (:require [clojure.test :as t]))
(t/deftest expected
  (t/is (thrown? NullPointerException (for [x [1]] (inc nil))))
  (t/is (thrown? NullPointerException (for [x [1] :let [y (inc nil)]] y)))
  (t/is (thrown? NullPointerException (for [x [1] y [(inc nil)]] x)))
  (t/is (thrown? NullPointerException (for [x [(inc nil)]] x)))
  (t/is (thrown? NullPointerException (doseq [x [1]] (inc nil))))
  (try (for [x [1] :when (pos? nil)] x) (catch NullPointerException _ nil))
  (t/is (thrown? NullPointerException (doall (for [x [1]] (inc nil))))))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [3 4 5 8] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (every? #(= :test (:source-kind %)) issues)))
  (let [xs (try (for [_ [1]] (inc nil)) (catch NullPointerException _ :caught))]
    (is (thrown? NullPointerException (first xs))))
  (is (= :caught (try (for [x [(inc nil)]] x) (catch NullPointerException _ :caught)))))

(deftest parser-assertions-match-the-exception-thrown-for-nil
  (let [file (parse/parse-string "parser_test.clj" "(ns parser-test (:require [clojure.test :as t]))
(t/deftest expecting-npe
  (t/is (thrown? NullPointerException (parse-long nil)))
  (t/is (thrown? NullPointerException (parse-double nil)))
  (t/is (thrown? NullPointerException (parse-boolean nil)))
  (t/is (thrown? NullPointerException (parse-uuid nil))))
(t/deftest expecting-invalid-argument
  (t/is (thrown? IllegalArgumentException (parse-long nil)))
  (t/is (thrown? IllegalArgumentException (parse-double nil)))
  (t/is (thrown? IllegalArgumentException (parse-boolean nil)))
  (t/is (thrown? IllegalArgumentException (parse-uuid nil))))
(t/is (thrown? NullPointerException (parse-long (do (inc nil) \"1\"))))
(t/is (thrown? IllegalArgumentException (inc nil)))
(t/is (thrown-with-msg? IllegalArgumentException #\"Expected\" (clojure.core/parse-long nil)))
(parse-long nil)")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [3 4 5 11 13 15] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (str/includes? (:message (first issues)) "parse-long throws IllegalArgumentException for nil"))
    (is (str/includes? (:message (nth issues 3)) "parse-uuid throws NullPointerException for nil"))
    (is (every? #(= "TSP2345" (:code %)) issues)))
  (doseq [parser [parse-long parse-double parse-boolean]]
    (is (thrown? IllegalArgumentException (parser nil))))
  (is (thrown? NullPointerException (parse-uuid nil))))

(deftest check-reports-split-source-and-test-diagnostics-in-mixed-files
  (let [root (.toFile (Files/createTempDirectory "typespec-kinds" (make-array FileAttribute 0)))
        file (io/file root "sample.clj")
        run (fn [opts]
              (let [status (volatile! nil)
                    text (with-out-str (vreset! status (#'main/check-cli root ["sample.clj"] opts {} nil)))]
                (is (= 1 @status))
                text))]
    (try
      (spit file "(ns sample (:require [clojure.test :as t]))
(inc :bad)
(t/deftest sample-test
  (inc :bad)
  (t/is (thrown? NullPointerException (inc nil)))
  (t/is (= (dec :bad) 1)))")
      (let [report (json/read-str (run {:json true}) :key-fn keyword)
            sarif (first (:runs (json/read-str (run {:sarif true}) :key-fn keyword)))
            totals {:source {:errors 1 :warnings 0} :test {:errors 2 :warnings 0}}]
        (is (= totals (:source-kind-counts report) (get-in sarif [:properties :source-kind-counts])))
        (is (= ["source" "test" "test"] (mapv :source-kind (:diagnostics report))
               (mapv #(get-in % [:properties :source-kind]) (:results sarif))))
        (is (str/includes? (run {:summary true})
                           "1 error(s) and 0 warning(s) in source, 2 error(s) and 0 warning(s) in tests."))
        (is (str/includes? (run {:summary true :source-kind :test})
                           "Matched 0 error(s) and 0 warning(s) in source, 2 error(s) and 0 warning(s) in tests."))
        (is (= {:source {:errors 0 :warnings 1} :test {:errors 0 :warnings 1}}
               (#'main/source-kind-counts [{:severity :warning} {:source-kind :test :severity :warning}]))))
      (finally (io/delete-file file true) (io/delete-file root true)))))

(deftest parallel-body-timings-are-aggregate-and-optional
  (let [files (mapv (fn [i]
                      (parse/parse-string (str "sensitive" i ".clj")
                                          (str "(ns sensitive" i ")\n(inc 1)")))
                    (range 32))
        run (fn [parallel?]
              (let [err (java.io.StringWriter.)]
                (binding [*err* err]
                  (timings/run true
                    #(check/check-files files {::check/parallel-bodies parallel?
                                               ::check/diagnostics-only true})))
                (is (not (str/includes? (str err) "sensitive")))
                (json/read-str (str err) :key-fn keyword)))
        {:keys [workers chunks worker-ms longest-chunk-ms await-ms retry-ms]} (:parallel-bodies (run true))]
    (is (<= 1 workers 8))
    (is (= 32 chunks))
    (is (<= 0 longest-chunk-ms worker-ms))
    (is (every? #(<= 0 %) [await-ms retry-ms]))
    (is (nil? (:parallel-bodies (run false))))))

(deftest parser-assertions-on-string-literals
  (let [file (parse/parse-string "parser_test.clj" "(ns parser-test (:require [clojure.test :as t]))
(t/is (thrown? NumberFormatException (parse-long \"no\")))
(t/is (thrown-with-msg? IllegalArgumentException #\"bad\" (clojure.core/parse-double \"oops\")))
(t/are [x] (thrown? Exception (parse-boolean x))
  \"false\"
  \"bad\")
(t/is (thrown? Exception (parse-uuid \"bad\")))
(t/is (thrown? Exception (throw (Exception.)) (parse-long \"no\")))
(let [parse-long (fn [_] (throw (Exception.)))] (t/is (thrown? Exception (parse-long \"no\"))))
(t/is (thrown? Exception (parse-long (throw (Exception.)))))
(t/is (nil? (parse-long \"no\")))")
        issues (:diagnostics (check/check-files [file] {}))]
    (is (= [2 3 5 6 7] (mapv (comp :row :pos) issues)) (pr-str issues))
    (is (every? #(and (= "TSP420-05" (:code %)) (= :test (:source-kind %))) issues))
    (is (= [true true false true true] (mapv #(str/includes? (:message %) "returns nil") issues))))
  (is (false? (parse-boolean "false")))
  (doseq [parser [parse-long parse-double parse-boolean parse-uuid]]
    (is (nil? (parser "bad")))))

(deftest json-shared-notes-retain-all-ids-and-count-distinct-sites
  (let [note {:file "contract.clj" :pos {:row 3 :col 1 :end-row 3 :end-col 5}
              :schema-pointer "/foo" :message "Malli callback schema"}
        issue (fn [id file] {:id id :file file :pos {:row 9 :col 1 :end-row 9 :end-col 4}
                             :severity :error :code "TSP2554" :message "arity" :related [note note]})
        a (issue "a" "a.clj")
        b (issue "b" "a.clj")
        c (issue "c" "b.clj")
        report #(#'main/check-report {:diagnostics %})]
    (is (not (contains? (report [a b]) :shared-notes)))
    (is (= [{:severity "error" :code "TSP2554" :use-sites 2 :diagnostic-ids ["a" "b" "c"]
             :note {:file "contract.clj" :range {:start [3 1] :end [3 5]}
                    :schema-pointer "/foo" :message "Malli callback schema"}}]
           (:shared-notes (report [a b c (assoc (issue "d" "d.clj") :severity :warning)]))))))

(deftest nullable-summary-and-filter-cover-unclassified-sites
  (let [issue {:id "a" :file "source.clj" :code "TSP2531" :severity :error :message "may be nil"
               :pos {:row 1 :col 1 :end-row 1 :end-col 2}}
        other (assoc issue :id "b" :code "TSP2345")
        reason (assoc issue :id "c" :reasons #{:search-miss})
        ds [issue other reason (assoc reason :id "d" :file "more.clj" :severity :warning)
            (assoc issue :id "e" :reasons #{:exception-message} :fixes [{:risk "review" :title "Edit" :edits []}])]
        report #(#'main/check-report {:diagnostics %})
        summary (:nullable-summary (report ds))
        output (with-out-str (#'main/print-diagnostic-summary ds false))
        [opts] (#'main/parse-args ["--reason" "unclassified"])]
    (is (= {:diagnostics 4 :by-reason [{:reason "search-miss" :count 2 :files 2 :with-fixes 0}
                                        {:reason "exception-message" :count 1 :files 1 :with-fixes 1}
                                        {:reason "unclassified" :count 1 :files 1 :with-fixes 0}]}
           summary))
    (is (= summary (:nullable-summary (report (reverse ds)))))
    (is (= [issue] (#'main/select-text-diagnostics ds opts)))
    (is (str/includes? output "--reason search-miss"))
    (is (str/includes? output "--reason unclassified"))
    (is (not (contains? (report [other]) :nullable-summary)))))

(deftest slow-form-cli
  (doseq [arg ["0" "-1" "101" "foo" "99999999999999999999999999"]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--slow-forms" (#'main/parse-args ["--slow-forms" arg]))))
  (let [[opts args] (#'main/parse-args ["--slow-forms" "2" "--json" "src"])]
    (is (= 2 (:slow-forms opts)))
    (is (:extended-diagnostics opts))
    (is (= ["src"] args))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--slow-forms"
                          (#'main/dispatch-command opts "coverage" [])))))

(deftest slow-form-breakdown-is-local-to-one-body
  (let [files (mapv (fn [i]
                      (parse/parse-string (str "src/sample" i ".clj")
                                          (str "(ns sample" i ")\n(defn sensitive [x] (inc \"private-value\"))\n(inc 1)")))
                    (range 32))
        run (fn [parallel? limit]
              (let [err (java.io.StringWriter.)]
                (binding [*err* err]
                  (timings/run true
                    #(check/check-files files {::check/parallel-bodies parallel?
                                               ::check/diagnostics-only true}) {:limit limit}))
                (is (not (re-find #"sensitive|private-value" (str err))))
                (json/read-str (str err) :key-fn keyword)))]
    (doseq [parallel? [true false]]
      (let [{:keys [slow-forms analysis-counts]} (run parallel? 100)]
        (is (= 96 (count slow-forms)))
        (is (apply >= (map :elapsed-ms slow-forms)))
        (is (every? #(and (str/starts-with? (:file %) "src/sample")
                          (#{1 2 3} (:row %)) (= 1 (:col %))
                          (= (if parallel? "parallel" "sequential") (:mode %))
                          (<= 0 (:other-ms %) (:elapsed-ms %))) slow-forms))
        (is (pos? (reduce + (keep #(get-in % [:analysis-counts :assignability]) slow-forms))))
        (doseq [[k n] analysis-counts]
          (is (<= (reduce + (keep #(get-in % [:analysis-counts k]) slow-forms)) n)))))
    (is (= 3 (count (:slow-forms (run true 3)))))
    (is (not (contains? (run false nil) :slow-forms)))))

(deftest argument-and-arity-summary-groups
  (let [base {:id "a" :file "app.clj" :code "TSP2345" :severity :error :message "wrong type"
              :pos {:row 1 :col 1 :end-row 1 :end-col 2}}
        ds [base (assoc base :id "b" :reasons #{:malli-regex})
            (assoc base :id "c" :reasons #{:malli-regex} :file "other.clj")
            (assoc base :id "d" :code "TSP2554" :reasons #{:callback-arity})]
        report (#'main/check-report {:diagnostics ds})
        opts (first (#'main/parse-args ["--reason" "unclassified" "--code" "TSP2345"]))
        output (with-out-str (#'main/print-diagnostic-summary ds false))]
    (is (= {:diagnostics 3 :by-reason [{:reason "malli-regex" :count 2 :files 2 :with-fixes 0}
                                        {:reason "unclassified" :count 1 :files 1 :with-fixes 0}]}
           (:argument-summary report)))
    (is (= "callback-arity" (get-in report [:arity-summary :by-reason 0 :reason])))
    (is (= [base] (#'main/select-text-diagnostics ds opts)))
    (is (str/includes? output "--code TSP2345 --reason malli-regex"))
    (is (str/includes? output "--code TSP2554 --reason callback-arity"))))

(deftest language-server-exposes-diagnostic-details-without-requiring-edits
  (let [root (.getCanonicalPath (io/file "."))
        uri (str (.toUri (.toPath (io/file root "src/example.clj"))))
        entry {:code "TSP8001" :file "src/example.clj" :pos {:row 1 :col 1 :end-row 1 :end-col 3}
               :message "incomplete" :severity :error :id "opaque"
               :reasons #{:unhandled-value :unhandled-nil} :missing-cases ["nil" "\"nil\""]}
        issues (atom [entry])
        opts {:default-root root :diagnostics (fn [& _] @issues) :diagnostic-data #'main/lsp-diagnostic-data}
        send-request (fn [state method params]
                       (#'lsp/message-result state opts {"jsonrpc" "2.0" "method" method "params" params "id" 1}))
        init (fn [data?] (send-request {:phase :new :documents {}} "initialize"
                                        {"capabilities" {"textDocument" {"diagnostic" {"dataSupport" data?}}}}))
        [ready response] (init true)
        pull (fn [state previous]
               (:result (second (send-request state "textDocument/diagnostic"
                                              {"textDocument" {"uri" uri} "previousResultId" previous}))))
        report (pull ready nil)
        details {:reasons ["unhandled-nil" "unhandled-value"] :missing-cases ["nil" "\"nil\""]}]
    (is (nil? (get-in response [:result :capabilities :codeActionProvider])))
    (is (= details (get-in report [:items 0 :data])))
    (is (= details (get-in (second (send-request ready "workspace/diagnostic" {}))
                           [:result :items 0 :items 0 :data])))
    (is (nil? (get-in (pull (first (init false)) nil) [:items 0 :data])))
    (is (= "unchanged" (:kind (pull ready (:resultId report)))))
    (reset! issues [(assoc entry :missing-cases ["nil" ":waiting"])])
    (is (= "full" (:kind (pull ready (:resultId report)))))))
