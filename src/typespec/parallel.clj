(ns typespec.parallel
  (:import [java.util.concurrent ExecutionException ForkJoinPool Future]))

(def ^:private ordered-work-pool
  (delay (ForkJoinPool. (min 8 (.availableProcessors (Runtime/getRuntime))))))

(defn ordered-mapv
  "Map independent work in batches, preserving input order and caller bindings."
  [f inputs]
  (let [input-count (count inputs)]
    (if (and (>= input-count 128) (< 1 (.availableProcessors (Runtime/getRuntime))))
      (let [^ForkJoinPool pool @ordered-work-pool
            batch-count (* 4 (.getParallelism pool))
            batch-size (quot (+ input-count (dec batch-count)) batch-count)
            loader (.getContextClassLoader (Thread/currentThread))
            tasks (mapv (fn [batch]
                          (bound-fn []
                            (let [thread (Thread/currentThread)
                                  previous (.getContextClassLoader thread)]
                              (if (identical? loader previous)
                                (mapv f batch)
                                (do
                                  (.setContextClassLoader thread loader)
                                  (try
                                    (mapv f batch)
                                    (finally (.setContextClassLoader thread previous))))))))
                        (partition-all batch-size inputs))]
        (try
          (into [] (mapcat (fn [^Future result] (.get result))) (.invokeAll pool tasks))
          (catch ExecutionException exception (throw (.getCause exception)))))
      (mapv f inputs))))
