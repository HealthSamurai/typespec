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

(defn return-stats! [{:keys [computed reused from-guard waits wait-nanos]}]
  (counts! {:returns-computed computed :returns-reused reused
            :returns-from-guards from-guard :return-waits waits})
  (swap! *stats* assoc :return-wait wait-nanos))

(def ^:private phases
  [[:discovery "Source discovery"] [:inputs "Read and parse"] [:contracts "Load contracts"]
   [:macro-preparation "Prepare macros"] [:environment "Build environment"]
   [:macro-contracts "Compile macro contracts"] [:guards "Analyze guards"]
   [:private-inputs "Infer private arguments"] [:multimethods "Check multimethods"]
   [:bodies "Check bodies"] [:effects "Check effects"] [:diagnostics "Finalize diagnostics"]
   [:cache "Incremental cache"] [:output "Format and write report"] [:other "Other"]])

(defn- ms [nanos] (/ (Math/round (/ (double nanos) 1000.0)) 1000.0))

(defn- report [data total]
  (let [wall (into {} (for [[k _] phases] [k (get data k 0)]))
        other (- total (reduce + (vals wall)))
        heap (.getHeapMemoryUsage (ManagementFactory/getMemoryMXBean))]
    {:counts (:counts data)
     :check-ms (ms (reduce + (map wall [:guards :private-inputs :multimethods :bodies :effects])))
     :wall-ms (update-vals (assoc wall :other other) ms)
     :worker-ms (update-vals (merge {:read-decode 0 :parse 0 :return-wait 0}
                                    (select-keys data [:read-decode :parse :return-wait])) ms)
     :heap-used-mib (quot (.getUsed heap) 1048576)
     :total-ms (ms total)}))

(defn- print-report [{:keys [counts wall-ms worker-ms heap-used-mib check-ms total-ms]}]
  (println "Extended diagnostics")
  (doseq [[k n] (sort counts)] (println (format "  %-27s %10d" (name k) n)))
  (println (format "  %-27s %10d MiB" "Heap used at end" heap-used-mib))
  (println "Elapsed time")
  (doseq [[k label] phases] (println (format "  %-27s %10.3f ms" label (wall-ms k))))
  (println (format "  %-27s %10.3f ms" "Type checking (subtotal)" check-ms))
  (println (format "  %-27s %10.3f ms" "Total check command" total-ms))
  (println "Worker time (overlaps elapsed time)")
  (doseq [[k n] (sort worker-ms)] (println (format "  %-27s %10.3f ms" (name k) n))))

(defn run [json? check]
  (binding [*stats* (atom {})]
    (let [started (System/nanoTime)
          result (check)
          stats (report @*stats* (- (System/nanoTime) started))]
      (binding [*out* *err*]
        (if json? (println (json/write-str stats)) (print-report stats))
        (flush))
      result)))
