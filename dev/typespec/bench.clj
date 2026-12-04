(ns typespec.bench
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [typespec.check :as check]
            [typespec.main :as main])
  (:import [com.sun.management ThreadMXBean]
           [java.lang.management ManagementFactory]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private default-component-count 20)
(def ^:private editor-file "src/bench/client0.clj")

(def ^:private ^ThreadMXBean allocation-counter
  (let [bean (ManagementFactory/getThreadMXBean)]
    (when (and (instance? ThreadMXBean bean) (.isThreadAllocatedMemorySupported ^ThreadMXBean bean))
      bean)))

(defn- thread-bytes []
  (when allocation-counter
    (let [bytes (.getCurrentThreadAllocatedBytes allocation-counter)]
      (when-not (neg? bytes) bytes))))

(defn- timed [operation]
  (let [before (thread-bytes)
        start (System/nanoTime)
        result (operation)
        elapsed (/ (- (System/nanoTime) start) 1e6)
        after (thread-bytes)]
    [result (cond-> {:ms elapsed}
              (and before after) (assoc :thread-bytes (- after before)))]))

(defn- provider-source [index step]
  (str "(ns bench.provider" index ")\n"
       "(defn total {:t/sig '[int? :-> number?]} [x]\n"
       "  (reduce + (map " step " [x 1 2 3])))\n"))

(defn- client-source [index]
  (str "(ns bench.client" index " (:require [bench.provider" index " :as provider]))\n"
       "(defn use-total {:t/sig '[int? :-> number?]} [x] (provider/total x))\n"))

(defn- write-fixture! [root component-count]
  (let [source-dir (io/file root "src" "bench")]
    (.mkdirs source-dir)
    (dotimes [index component-count]
      (spit (io/file source-dir (str "provider" index ".clj")) (provider-source index "inc"))
      (spit (io/file source-dir (str "client" index ".clj")) (client-source index))
      (spit (io/file source-dir (str "unrelated" index ".clj"))
            (str "(ns bench.unrelated" index ")\n"
                 (apply str (for [function (range 8)]
                              (str "(defn value" function " [x]\n"
                                   "  (let [items (map inc [1 2 3])]\n"
                                   "    (if (int? x) (reduce + x items) x)))\n"))))))
    (io/file source-dir "provider0.clj")))

(defn- measure [root file-count expected-incremental]
  (let [[result sample] (timed #(main/run-check root [] {::check/diagnostics-only true
                                                         :incremental (some? expected-incremental)}))]
    (when (or (seq (:diagnostics result))
              (not= file-count (:files result))
              (not= expected-incremental (:incremental result)))
      (throw (ex-info "unexpected benchmark result"
                      (assoc (select-keys result [:diagnostics :files :incremental])
                             :expected-incremental expected-incremental))))
    sample))

(defn- measure-hover [root session buffer]
  (let [point {"command" "type-at" "file" editor-file "line" (if buffer 3 2) "column" 51}
        request (cond-> point buffer (assoc "text" buffer))
        [result sample] (timed #(#'main/serve-request root [] session request))]
    (when-not (and (= "number?" (:type result))
                   (= ["bench.provider0/total"] (mapv :name (:definitions result))))
      (throw (ex-info "unexpected benchmark hover" result)))
    sample))

(defn- measure-round [root file-count changed-file session round]
  (let [check (measure root file-count nil)
        cold (do (io/delete-file (io/file root ".typespec" "check-cache.edn") true)
                 (measure root file-count {:checked file-count :reused 0}))
        warm (measure root file-count {:checked 0 :reused file-count})
        edited (do (spit changed-file (provider-source 0 (if (even? round) "dec" "inc")))
                   (measure root file-count {:checked 2 :reused (- file-count 2)}))
        saved-hover (measure-hover root session nil)
        buffer-hover (measure-hover root session (str "\n" (client-source 0)))]
    {:check check :empty-cache cold :warm-cache warm :after-provider-edit edited
     :saved-hover saved-hover :buffer-hover buffer-hover}))

(defn- median [samples]
  (let [sorted (vec (sort samples))
        middle (quot (count sorted) 2)]
    (if (odd? (count sorted))
      (sorted middle)
      (/ (+ (sorted (dec middle)) (sorted middle)) 2.0))))

(defn- summarize [samples]
  (let [timings (mapv :ms samples)
        bytes (mapv :thread-bytes samples)]
    (cond-> {:median-ms (median timings) :samples-ms timings}
      (every? some? bytes) (assoc :median-thread-bytes (median bytes) :samples-thread-bytes bytes))))

(defn -main [& args]
  (let [[count-arg & settings] (if (= "--components" (first args)) (cons "7" args) args)
        [option components-arg & extra] settings
        iterations (if count-arg (parse-long count-arg) 7)
        component-count (if option (some-> components-arg parse-long) default-component-count)]
    (when (or (seq extra) (and option (not= "--components" option))
              (not (pos-int? iterations)) (not (pos-int? component-count)))
      (throw (ex-info "usage: clojure -M:bench [positive iteration count] [--components positive count]" {})))
    (let [file-count (* 3 component-count)
          root (.toFile (Files/createTempDirectory "typespec-bench-" (make-array FileAttribute 0)))
          warmup-rounds 5]
      (try
        (let [changed-file (write-fixture! root component-count)
              session (#'main/session-opts {::main/capture-sources true})]
          (dotimes [round warmup-rounds]
            (measure-round root file-count changed-file session round))
          (let [results (mapv #(measure-round root file-count changed-file session %) (range warmup-rounds (+ warmup-rounds iterations)))
                measurements (into {}
                                   (map (fn [scenario] [scenario (summarize (mapv scenario results))]))
                                   [:check :empty-cache :warm-cache :after-provider-edit :saved-hover :buffer-hover])]
            (println (json/write-str {:files file-count
                                     :iterations iterations
                                     :warmup-rounds warmup-rounds
                                     :java (System/getProperty "java.runtime.version")
                                     :measurements measurements}))))
        (finally
          (doseq [file (reverse (file-seq root))]
            (io/delete-file file true)))))))
