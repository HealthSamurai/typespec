(ns typespec.timings
  "Optional per-invocation statistics. Never put this state in the cache key or project result."
  (:require [clojure.data.json :as json])
  (:import [java.lang.management ManagementFactory]))

(def ^:dynamic *stats* nil)

(defn start []
  (when *stats* (System/nanoTime)))

(defn elapsed! [key started]
  (when started
    (let [nanos (- (System/nanoTime) started)]
      (swap! *stats* update key (fnil + 0) nanos))))

(defmacro timed [key expression]
  `(let [started# (start)]
     (try ~expression (finally (elapsed! ~key started#)))))

(defn counts! [values]
  (when *stats* (swap! *stats* update :counts merge values)))

(defn body-chunk! [started]
  (when started
    (let [elapsed (- (System/nanoTime) started)]
      (swap! *stats* (fn [stats]
                       (-> stats
                           (update :body-chunks (fnil inc 0))
                           (update :body-worker (fnil + 0) elapsed)
                           (update :longest-chunk (fnil max 0) elapsed)))))))

(def return-misses
  [:return-miss-empty :return-miss-mode :return-miss-display :return-miss-guards :return-miss-replay])

(def return-outcomes [:return-stored :return-skip-definition :return-skip-observations])

(defn return-stats! [{:keys [computed reused from-guard waits] :as stats}]
  (counts! (assoc (select-keys stats (into (conj return-misses :return-bypass :return-empty-repeat)
                                           return-outcomes))
                  :returns-computed computed :returns-reused reused
                  :returns-from-guards from-guard :return-waits waits)))

(def ^:private phases
  [[:discovery "Source discovery"] [:inputs "Read and parse"] [:contracts "Load contracts"]
   [:macro-preparation "Prepare macros"] [:environment "Build environment"]
   [:macro-contracts "Compile macro contracts"] [:guards "Analyze guards"]
   [:private-inputs "Infer private arguments"] [:multimethods "Check multimethods"]
   [:bodies "Check bodies"] [:effects "Check effects"] [:diagnostics "Finalize diagnostics"]
   [:cache "Incremental cache"] [:output "Format and write report"] [:other "Other"]])

(defn- ms [nanos] (/ (Math/round (/ (double nanos) 1000.0)) 1000.0))

;; Each worker owns one clock. Charge a nested check to its innermost
;; category, including recursive calls, then resume the caller's clock.
(def ^:private checks
  [:assignability :narrowing :java-overloads :return-inference :callback-inference :return-check :malli-schema :return-wait])

(def ^:dynamic *check-clocks* nil)

(defn- check-clocks [workers]
  (ThreadLocal/withInitial
   (reify java.util.function.Supplier
     (get [_]
       ;; Slot 0 stores the active category, slot 1 the last transition.
       ;; Separate slots hold elapsed nanoseconds and entry counts per check.
       (let [clock (long-array (+ 2 (* 2 (count checks))))]
         (swap! workers conj clock)
         clock)))))

(defn switch-check! ^long [^longs clock ^long category ^long now]
  (let [previous (aget clock 0)]
    (when (pos? previous)
      (aset clock previous (+ (aget clock previous) (- now (aget clock 1)))))
    (aset clock 0 category)
    (aset clock 1 now)
    previous))

(defmacro measured [key expression]
  (let [index (.indexOf ^java.util.List checks key)]
    (when (neg? index)
      (throw (IllegalArgumentException. (str "Unknown check " key))))
    `(if-let [^ThreadLocal clocks# *check-clocks*]
       (let [^"[J" clock# (.get clocks#)
             slot# ~(+ 2 (count checks) index)
             previous# (switch-check! clock# ~(+ index 2) (System/nanoTime))]
         (aset clock# slot# (unchecked-inc (aget clock# slot#)))
         (try ~expression (finally (switch-check! clock# previous# (System/nanoTime)))))
       ~expression)))

(defn- check-totals [workers offset]
  (into {} (map-indexed (fn [i key]
                          [key (reduce + 0 (map #(aget ^longs % (+ i offset)) workers))])
                        checks)))

(def ^:dynamic *slow-forms* nil)

(defn- retain-form [entries limit rank clocks]
  (let [entries (assoc entries rank clocks)]
    (if (> (count entries) limit) (dissoc entries (ffirst entries)) entries)))

(defn measure-form [mode infer ctx form]
  ;; A top-level body starts and ends outside any measured check.
  ;; Keep only clock snapshots and coordinates, never the syntax tree.
  (if-let [{:keys [limit entries]} *slow-forms*]
    (let [^longs clock (.get ^ThreadLocal *check-clocks*)
          before (aclone clock)
          start (System/nanoTime)
          result (infer ctx form)
          elapsed (- (System/nanoTime) start)
          {:keys [row col]} (:pos form)
          file (get-in ctx [:file :file])
          current @entries]
      (when (and file row col
                 (or (< (count current) limit) (>= elapsed (first (ffirst current)))))
        (swap! entries retain-form limit [elapsed file row col mode] [before (aclone clock)]))
      result)
    (infer ctx form)))

(defn- form-report [[[elapsed file row col mode] [^longs before ^longs after]]]
  (let [delta (fn [slot] (- (aget after slot) (aget before slot)))
        totals (fn [offset]
                 (into {} (keep-indexed (fn [i key]
                                          (let [v (delta (+ i offset))]
                                            (when (pos? v) [key v])))
                                        checks)))
        nanos (totals 2)]
    {:file ((:display-file *slow-forms*) file) :row row :col col :mode mode :elapsed-ms (ms elapsed)
     :analysis-ms (update-vals nanos ms)
     :analysis-counts (totals (+ 2 (count checks)))
     :other-ms (ms (- elapsed (reduce + 0 (vals nanos))))}))

(defn- report [data total workers]
  (let [wall (into {} (for [[k _] phases] [k (get data k 0)]))
        nanos (check-totals workers 2)
        calls (check-totals workers (+ 2 (count checks)))
        other (- total (reduce + (vals wall)))
        heap (.getHeapMemoryUsage (ManagementFactory/getMemoryMXBean))]
    (cond->
      {:counts (:counts data)
       :check-ms (ms (reduce + (map wall [:guards :private-inputs :multimethods :bodies :effects])))
       :wall-ms (update-vals (assoc wall :other other) ms)
       :worker-ms (update-vals (merge {:read-decode 0 :parse 0 :return-wait (:return-wait nanos)}
                                      (select-keys data [:read-decode :parse])) ms)
       :analysis-ms (update-vals nanos ms)
       :analysis-counts calls
       :analysis-us-per-call (into {} (for [[k n] calls :when (pos? n)]
                                        [k (/ (Math/round (/ (double (nanos k)) n)) 1000.0)]))
       :heap-used-mib (quot (.getUsed heap) 1048576)
       :total-ms (ms total)}
      *slow-forms*
      (assoc :slow-forms (mapv form-report (rseq @(:entries *slow-forms*))))
      (:body-chunks data)
      (assoc :parallel-bodies {:workers (get-in data [:counts :body-workers])
                               :chunks (:body-chunks data)
                               :worker-ms (ms (:body-worker data))
                               :longest-chunk-ms (ms (:longest-chunk data))
                               :await-ms (ms (get data :body-await 0))
                               :retry-ms (ms (get data :body-retry 0))}))))

(defn- print-report [{:keys [counts wall-ms worker-ms analysis-ms analysis-counts analysis-us-per-call parallel-bodies
                             heap-used-mib check-ms total-ms slow-forms]}]
  (println "Extended diagnostics")
  (doseq [[k n] (sort counts)] (println (format "  %-27s %10d" (name k) n)))
  (println (format "  %-27s %10d MiB" "Heap used at end" heap-used-mib))
  (println "Elapsed time")
  (doseq [[k label] phases] (println (format "  %-27s %10.3f ms" label (wall-ms k))))
  (println (format "  %-27s %10.3f ms" "Type checking (subtotal)" check-ms))
  (println (format "  %-27s %10.3f ms" "Total check command" total-ms))
  (println "Worker time (overlaps elapsed time)")
  (doseq [[k n] (sort worker-ms)] (println (format "  %-27s %10.3f ms" (name k) n)))
  (when parallel-bodies
    (let [{:keys [workers chunks worker-ms longest-chunk-ms await-ms retry-ms]} parallel-bodies]
      (println (format "Parallel bodies (%d workers, %d chunks)" workers chunks))
      (doseq [[label n] [["Total worker time" worker-ms] ["Longest chunk" longest-chunk-ms]
                         ["Wait for ordered results" await-ms] ["Sequential retries" retry-ms]]]
        (println (format "  %-27s %10.3f ms" label n)))))
  (println "Selected checks (worker time, nested checks counted once)")
  (doseq [[k n] (sort analysis-ms)]
    (println (str (format "  %-27s %10.3f ms  %10d calls" (name k) n (analysis-counts k))
                  (when-let [cost (analysis-us-per-call k)]
                    (format "  %10.3f us/call" cost)))))
  (when slow-forms
    (println "Slowest top-level forms (body checks)")
    (doseq [{:keys [file row col mode elapsed-ms analysis-ms analysis-counts other-ms]} slow-forms]
      (println (format "  %s:%d:%d  %s  %.3f ms" file row col (name mode) elapsed-ms))
      (doseq [[k n] (sort-by val > analysis-ms)]
        (println (format "    %-25s %10.3f ms  %d calls" (name k) n (analysis-counts k))))
      (println (format "    %-25s %10.3f ms" "other" other-ms)))))

(defn- run-measured [json? check]
  (let [workers (atom [])]
    (binding [*stats* (atom {}) *check-clocks* (check-clocks workers)]
      (let [started (System/nanoTime)
            result (check)
            stats (report @*stats* (- (System/nanoTime) started) @workers)]
        (binding [*out* *err*]
          (if json? (println (json/write-str stats)) (print-report stats))
          (flush))
        result))))

(defn run
  ([json? check] (run json? check nil))
  ([json? check {:keys [limit display-file] :or {display-file identity}}]
   (binding [*slow-forms* (when limit {:limit limit :display-file display-file :entries (atom (sorted-map))})]
     (run-measured json? check))))
